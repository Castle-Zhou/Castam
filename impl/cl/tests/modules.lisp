(in-package #:castam-tests)

(in-suite castam-integration-tests)

(defun modules-temp-directory ()
  (let* ((root
           (merge-pathnames
            (format nil "castam-modules-~D-~D/"
                    (get-universal-time)
                    (random 1000000))
            #p"/tmp/"))
         (directory (merge-pathnames root #p"/")))
    (ensure-directories-exist directory)
    directory))

(defun modules-write-file (root relative source)
  (let ((path (merge-pathnames relative root)))
    (ensure-directories-exist path)
    (with-open-file (output path
                            :direction :output
                            :if-exists :supersede
                            :external-format :utf-8)
      (write-string source output))
    path))

(defun modules-write-module (root module-name source)
  (modules-write-file root (format nil "~A.ctm" module-name) source))

(defun modules-runtime-error-code (thunk)
  (handler-case
      (progn (funcall thunk) nil)
    (castam::runtime-error (condition)
      (castam::runtime-error-code condition))))

(defun modules-diagnostic-code (result)
  (if (castam::diagnostic-p result)
      (castam::diagnostic-code result)
      :ok))

(defun modules-make-project (&rest files)
  (let ((root (modules-temp-directory)))
    (loop for (name source) on files by #'cddr
          do (modules-write-module root name source))
    root))

(test modules-module-import-binding-and-bare-import
  (let* ((root
           (modules-make-project
            "util"
            "double: Int -> Int = x => x * 2
label: String = \"util\"
export { double, label }"
            "main"
            "util = import(\"util\")
main: () -> Int = () => util.double(21)"
            "bare"
            "import(\"util\")
main: () -> String = () => label"))
         (value (castam:run-project root :module "main"))
         (bare-value (castam:run-project root :module "bare"))
         (checked (castam:check-project root :module "main")))
    (is (castam::rt-integer-p value))
    (is (= 42 (castam::rt-integer-value value)))
    (is (castam::rt-string-p bare-value))
    (is (equal "util" (castam::rt-string-value bare-value)))
    (is (castam::checked-program-p checked))
    (is (find "util:double"
              (castam::checked-program-runtime-definitions checked)
              :key #'castam::core-definition-id :test #'string=))
    (is (find "util:$export"
              (castam::checked-program-runtime-definitions checked)
              :key #'castam::core-definition-id :test #'string=))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-module-exported-type-and-constructor
  (let* ((root
           (modules-make-project
            "color"
            "Color = choice { Red, Green }
describe: Color -> String = (@Red) => \"red\" <| (@Green) => \"green\"
export { Color, describe }"
            "main"
            "import(\"color\")
main: () -> String = () => describe(Red)"))
         (result (castam:run-project root :module "main")))
    (is (castam::rt-string-p result))
    (is (equal "red" (castam::rt-string-value result)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-lexical-constructor-import-scope
  (let* ((root
           (modules-make-project
            "alpha"
            "Alpha = choice { Tag(Int) }
AlphaDup = choice { Tag(Int) }
export { Alpha, AlphaDup }"
            "beta"
            "Beta = choice { Tag(Int) }
export { Beta }"
            "open_ok"
            "import(\"beta\")
main: () -> Int = () =>
  let x = Tag(42) in
  match (x) { (@Tag(n)) => n }"
            "selective_ok"
            "@{ Alpha } = import(\"alpha\")
main: () -> Int = () =>
  let x = Tag(7) in
  match (x) { (@Tag(n)) => n }"
            "qualified_no_leak"
            "B = import(\"beta\")
main: () -> B.Beta = () =>
  let x = Tag(1) in x"
            "ambiguous_imports"
            "import(\"alpha\")
import(\"beta\")
main: () -> Beta = () =>
  let x = Tag(1) in x"
            "ambiguous_disambiguated"
            "@{ Alpha } = import(\"alpha\")
@{ Beta } = import(\"beta\")
main: () -> Int = () =>
  let a: Alpha = Tag(10) in
  let b = (Tag(32) as Beta) in
  match (a, b) { (@Tag(x), @Tag(y)) => x + y }")))
    (is (= 42 (castam::rt-integer-value
               (castam:run-project root :module "open_ok"))))
    (is (= 7 (castam::rt-integer-value
              (castam:run-project root :module "selective_ok"))))
    (is (eq :unknown-name
            (modules-diagnostic-code
             (castam:check-project root :module "qualified_no_leak"))))
    (is (eq :ambiguous-constructor
            (modules-diagnostic-code
             (castam:check-project root :module "ambiguous_imports"))))
    (is (= 42 (castam::rt-integer-value
               (castam:run-project root :module "ambiguous_disambiguated"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-module-privacy
  (let* ((root
           (modules-make-project
            "util"
            "double: Int -> Int = x => x * 2
secret: Int -> Int = x => x + 1
export { double }"
            "main"
            "util = import(\"util\")
main: () -> Int = () => util.secret(1)"))
         (result (castam:check-project root :module "main")))
    (is (eq :missing-field (modules-diagnostic-code result)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-module-diamond-graph-and-cache
  (let* ((root
           (modules-make-project
            "base"
            "ten: Int = 10
export { ten }"
            "left"
            "import(\"base\")
left: () -> Int = () => ten
export left"
            "right"
            "import(\"base\")
right: () -> Int = () => ten
export right"
            "main"
            "import(\"left\")
import(\"right\")
main: () -> Int = () => left() + right()"))
         (result (castam:run-project root :module "main"))
         (checked (castam:check-project root :module "main"))
         (runtime-ids
           (mapcar #'castam::core-definition-id
                   (castam::checked-program-runtime-definitions checked))))
    (is (castam::rt-integer-p result))
    (is (= 20 (castam::rt-integer-value result)))
    (is (= 1 (count "base:$export" runtime-ids :test #'string=)))
    (is (= 1 (count "base:ten" runtime-ids :test #'string=)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-module-errors
  (let* ((cycle-root
           (modules-make-project
            "a" "b = import(\"b\")
x: Int = 1"
            "b" "a = import(\"a\")
x: Int = 1"))
         (cycle (castam:check-project cycle-root :module "a")))
    (is (eq :module-cycle (modules-diagnostic-code cycle)))
    (uiop:delete-directory-tree cycle-root :validate t :if-does-not-exist :ignore))
  (let* ((path-root
           (modules-make-project
            "main" "x = import(\"../evil\")
main: () -> Int = () => 1"))
         (result (castam:check-project path-root :module "main")))
    (is (eq :invalid-module-path (modules-diagnostic-code result)))
    (uiop:delete-directory-tree path-root :validate t :if-does-not-exist :ignore))
  (let* ((missing-root
           (modules-make-project
            "main" "x = import(\"missing\")
main: () -> Int = () => 1"))
         (result (castam:check-project missing-root :module "main")))
    (is (eq :module-not-found (modules-diagnostic-code result)))
    (uiop:delete-directory-tree missing-root :validate t :if-does-not-exist :ignore))
  (let* ((declaration-only-root
           (modules-make-project
            "main" "x = import(\"dev\")
main: () -> Int = () => 1"))
         (dpath (merge-pathnames "dev.d.ctm" declaration-only-root)))
    (with-open-file (output dpath :direction :output :if-exists :supersede)
      (write-string "Device: Type = oracle" output))
    (let ((result (castam:check-project declaration-only-root :module "main")))
      (is (eq :missing-module-implementation
              (modules-diagnostic-code result))))
    (uiop:delete-directory-tree declaration-only-root :validate t :if-does-not-exist :ignore))
  (let* ((reserved-root
           (modules-make-project
            "main" "x = import(\"foo.d\")
main: () -> Int = () => 1"))
         (result (castam:check-project reserved-root :module "main")))
    (is (eq :reserved-module-name (modules-diagnostic-code result)))
    (uiop:delete-directory-tree reserved-root :validate t :if-does-not-exist :ignore)))

(test modules-module-export-entry
  (let* ((root
           (modules-make-project
            "main"
            "main: () -> Int = () => 7
export main"))
         (value (castam:run-project root :module "main" :entry "main")))
    (is (castam::rt-integer-p value))
    (is (= 7 (castam::rt-integer-value value)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-parser-bare-import-item
  (let ((program (parse-program-raw "import(\"util\")
main: () -> Int = () => 1")))
    (is (castam::surface-import-p
         (first (castam::surface-program-items program))))))

(test modules-oracle-declarations-and-ffi-bindings
  (let* ((root (modules-temp-directory))
         (math-declaration
           "cSin: (Float) -> Float = oracle
cCos: (Float) -> Float = oracle")
         (math-binding
           "target = \"native\"
libraries = [
  { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] }
]
cSin = oracle {
  library = \"libm\", symbol = \"sin\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}
cCos = oracle {
  library = \"libm\", symbol = \"cos\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}")
         (math-implementation
           "sin: (Float) -> Float = x => cSin(x)
cos: (Float) -> Float = x => cCos(x)
export { sin, cos }"))
    (modules-write-file root "math.d.ctm" math-declaration)
    (modules-write-file root "math.ffi.ctm" math-binding)
    (modules-write-file root "math.ctm" math-implementation)
    (let ((checked (castam:check-project root :module "math")))
      (is (castam::checked-program-p checked))
      (is (find "math:cSin"
                (castam::checked-program-runtime-definitions checked)
                :key #'castam::core-definition-id :test #'string=))
      (is (eq :oracle
              (castam::core-definition-kind
               (find "math:cSin"
                     (castam::checked-program-runtime-definitions checked)
                     :key #'castam::core-definition-id :test #'string=)))))
    (modules-write-file root "app.ctm"
                       "import(\"math\")
main: () -> Float = () => sqrt(9.0)")
    (modules-write-file root "math.ctm"
                       "sin: (Float) -> Float = x => cSin(x)
cos: (Float) -> Float = x => cCos(x)
sqrt: (Float) -> Float = x => sqrtForeign(x)
export { sin, cos, sqrt }")
    (modules-write-file root "math.d.ctm"
                       "cSin: (Float) -> Float = oracle
cCos: (Float) -> Float = oracle
sqrtForeign: (Float) -> Float = oracle")
    (modules-write-file root "math.ffi.ctm"
                       "target = \"native\"
libraries = [ { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] } ]
cSin = oracle {
  library = \"libm\", symbol = \"sin\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}
cCos = oracle {
  library = \"libm\", symbol = \"cos\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}
sqrtForeign = oracle {
  library = \"libm\", symbol = \"sqrt\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}")
    (let ((value (castam:run-project root :module "app")))
      (is (castam::rt-float-p value))
      (is (= 3.0d0 (castam::rt-float-value value))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory))
         (device-declaration
           "Device: Type = oracle
deviceOpen: (String, affine IO) -> { device: linear Device, io: affine IO } = oracle
deviceClose: (linear Device, affine IO) -> affine IO = oracle")
         (device-binding
           "target = \"native\"
libraries = [
  { id = \"devicelib\", name = \"mydevice\", mode = \"dynamic\", search = [] }
]
Device = oracle {
  representation = \"opaque-handle\",
  table = \"device-handles\",
  cleanup = \"deviceClose\"
}
deviceOpen = oracle {
  library = \"devicelib\", symbol = \"device_open\", abi = \"c\",
  purity = \"effect\", args = [\"utf8-string\"],
  result = { handle = \"Device\" }, failure = \"runtime-error\"
}
deviceClose = oracle {
  library = \"devicelib\", symbol = \"device_close\", abi = \"c\",
  purity = \"effect\", args = [{ handle = \"Device\" }],
  result = \"unit\", failure = \"runtime-error\"
}")
         (device-implementation
           "openDevice: (String, affine IO) -> { device: linear Device, io: affine IO }
openDevice = (path, io) => deviceOpen(path, io)
closeDevice: (linear Device, affine IO) -> affine IO
closeDevice = (device, io) => deviceClose(device, io)
export { Device, openDevice, closeDevice }"))
    (modules-write-file root "device.d.ctm" device-declaration)
    (modules-write-file root "device.ffi.ctm" device-binding)
    (modules-write-file root "device.ctm" device-implementation)
    (is (castam::checked-program-p
         (castam:check-project root :module "device")))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-declaration-validation-classification
  (let* ((valid-source
           "Device: Type = oracle
f: (Int) -> Int
Color = choice { Red, Green }
Point = { x: Int, y: Int }
BoxOf <- (A: Type) => choice { Box(A) }
LocalSized = interface (A: Type) => { size: (A) -> Int }
showColor: (Color) -> String = oracle")
         (valid-program (parse-program-raw valid-source)))
    (multiple-value-bind (allowed diagnostics)
        (castam::validate-declaration-items
         (castam::surface-program-items valid-program))
      (is (null diagnostics))
      (is (= 7 (length allowed)))))
  (dolist (case
           (list
            (list "x = 1" :runtime-definition)
            (list "x: Int = 1" :runtime-definition)
            (list "f = (x: Int) => x + 1" :runtime-definition)
            (list "impl LocalSized(Int) = {}" :impl)
            (list "@Some(x) = Some(1)" :pattern-binding)))
    (let* ((source (first case))
           (program (parse-program-raw source)))
      (multiple-value-bind (allowed diagnostics)
          (castam::validate-declaration-items
           (castam::surface-program-items program))
        (is (null allowed))
        (is (= 1 (length diagnostics)))
        (when diagnostics
          (is (eq :invalid-declaration
                  (castam::diagnostic-code (first diagnostics))))
          (is (eq (second case)
                  (getf (castam::diagnostic-details
                         (first diagnostics))
                        :kind)))))))
  (let ((program
          (parse-program-raw "Device: Type = oracle
Device: Type = oracle")))
    (multiple-value-bind (allowed diagnostics)
        (castam::validate-declaration-items
         (castam::surface-program-items program))
      (is (= 1 (length allowed)))
      (is (= 1 (length diagnostics)))
      (when diagnostics
        (is (eq :duplicate-oracle
                (castam::diagnostic-code (first diagnostics))))))))

(test modules-paired-declaration-overlay
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "shape.d.ctm"
                        "ShapeShow = interface (A: Type) => { show: (A) -> String }
Shape = choice { Circle(Int), Rect(Int, Int) }
area: (Shape) -> Int
label: (Shape) -> String")
    (modules-write-file root "shape.ctm"
                        "area = (@Circle(r)) => r * r
  <| (@Rect(w, h)) => w * h
label = (@Circle(r)) => \"circle\"
  <| (@Rect(w, h)) => \"rect\"
impl ShapeShow(Shape) = {
  show = (@Circle(r)) => \"/\"
    <| (@Rect(w, h)) => \"[]\"
}
export { Shape, ShapeShow, area, label }")
    (modules-write-file root "app.ctm"
                        "import(\"shape\")
import impl \"shape\"
main: () -> Int = () => area(Circle(3)) + area(Rect(2, 4))")
    (let ((checked (castam:check-project root :module "shape"))
          (value (castam:run-project root :module "app")))
      (is (castam::checked-program-p checked))
      (is (castam::rt-integer-p value))
      (is (= 17 (castam::rt-integer-value value))))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "util.ctm"
                        "Color = choice { Red, Green }
export { Color }")
    (modules-write-file root "palette.d.ctm"
                        "import(\"util\")
favorite: (Color) -> Color")
    (modules-write-file root "palette.ctm"
                        "favorite = c => c
export { favorite }")
    (is (castam::checked-program-p
         (castam:check-project root :module "palette")))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm" "f: (Int) -> Int")
    (modules-write-file root "bad.ctm" "x: Int = 1")
    (let ((result (castam:check-project root :module "bad")))
      (is (eq :missing-definition (modules-diagnostic-code result)))
      (is (search "bad.d.ctm" (castam::diagnostic-path result))))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm" "f: (Int) -> Int")
    (modules-write-file root "bad.ctm"
                        "f: (Int) -> Int = x => x
export { f }")
    (is (eq :duplicate-definition
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm" "f: (Int) -> Int = x => x")
    (modules-write-file root "bad.ctm" "main: () -> Int = () => 1")
    (let ((result (castam:check-project root :module "bad")))
      (is (eq :invalid-declaration (modules-diagnostic-code result)))
      (is (search "bad.d.ctm" (castam::diagnostic-path result))))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore)))

(test modules-standalone-declaration-module
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "types.d.ctm"
                        "Color = choice { Red, Blue }
ColorList = List(Color)
BoolPred = interface (A: Type) => { check: (A) -> Bool }
export { Color, ColorList, BoolPred }")
    (modules-write-file root "main.ctm"
                        "import(\"types\")
main: () -> Color = () => Red")
    (let ((analysis (castam:analyze-project root :module "types"))
          (checked (castam:check-project root :module "main"))
          (value (castam:run-project root :module "main")))
      (is (null (castam::analysis-result-diagnostics analysis)))
      (is (search "types.d.ctm" (castam::analysis-result-path analysis)))
      (is (not (null (castam::analysis-result-surface analysis))))
      (is (castam::checked-program-p checked))
      (is (castam::rt-constructor-p value))
      (is (equal "Red" (castam::rt-constructor-name value))))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "types.d.ctm"
                        "Color = choice { Red, Blue }
f: (Color) -> Int
export { Color, f }")
    (modules-write-file root "main.ctm"
                        "import(\"types\")
main: () -> Color = () => Red")
    (let ((result (castam:check-project root :module "types")))
      (is (eq :unbacked-declaration
              (modules-diagnostic-code result)))
      (is (search "types.d.ctm" (castam::diagnostic-path result))))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "types.d.ctm"
                        "Color = choice { Red, Blue }
f: (Color) -> Int
export { Color }")
    (is (castam::checked-program-p
         (castam:check-project root :module "types")))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore)))

(test modules-declaration-file-entry-analysis
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm"
                        "x: Int = 1
f: (Int) -> Int")
    (modules-write-file root "bad.ctm" "main: Int = \"oops\"")
    (let* ((analysis
             (castam:analyze-file
              (namestring (merge-pathnames "bad.d.ctm" root))))
           (paths
             (mapcar #'castam::diagnostic-path
                     (castam::analysis-result-diagnostics analysis))))
      (is (castam::analysis-result-p analysis))
      (is (some (lambda (path)
                  (and path (search "bad.d.ctm" path)))
                paths))
      (is (some (lambda (path)
                  (and path (search "bad.ctm" path)))
                paths)))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "run.d.ctm" "main: () -> Int")
    (modules-write-file root "run.ctm" "main = () => 42")
    (let ((value
            (castam:run-file
             (namestring (merge-pathnames "run.d.ctm" root)))))
      (is (castam::rt-integer-p value))
      (is (= 42 (castam::rt-integer-value value))))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore)))

(test modules-declaration-cache-fingerprint
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "lib.d.ctm" "f: (Int) -> Int")
    (modules-write-file root "lib.ctm"
                        "f = x => x + 1
export { f }")
    (modules-write-file root "main.ctm"
                        "import(\"lib\")
main: () -> Int = () => f(1)")
    (let ((castam::*module-analysis-cache*
            (make-hash-table :test #'equal))
          (castam::*module-analysis-cache-hits* 0)
          (castam::*module-analysis-cache-misses* 0))
      (castam:analyze-project root :module "main")
      (is (= 2 castam::*module-analysis-cache-misses*))
      (castam:analyze-project root :module "main")
      (is (= 1 castam::*module-analysis-cache-hits*))
      (modules-write-file root "lib.d.ctm"
                          "Point = { x: Int }
f: (Int) -> Int")
      (setf castam::*module-analysis-cache-misses* 0
            castam::*module-analysis-cache-hits* 0)
      (castam:analyze-project root :module "main")
      (is (= 2 castam::*module-analysis-cache-misses*))
      (is (= 0 castam::*module-analysis-cache-hits*)))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore)))

(test modules-ffi-manifest-quoted-values
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source "target = native"))
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source
     "oracle f = {
  library = \"lib\", symbol = \"f\", abi = \"c\",
  purity = \"pure\", args = [\"i64\"], result = \"i64\", failure = \"none\"
}"))
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source
     "f = oracle {
  library = \"lib\", symbol = \"f\", abi = \"c\",
  purity = \"pure\", args = [i64], result = i64, failure = \"none\"
}"))
  (is (castam::ffi-manifest-p
       (castam::parse-ffi-manifest-source
        "target = \"native\"
f = oracle {
  library = \"lib\", symbol = \"f\", abi = \"c\",
  purity = \"pure\", args = [\"i64\"], result = \"i64\", failure = \"none\"
}"))))

(test modules-ffi-manifest-field-types
  (is (castam::ffi-manifest-p
       (castam::parse-ffi-manifest-source
        "libraries = [
  { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] }
]")))
  (is (castam::ffi-manifest-p
       (castam::parse-ffi-manifest-source
        "libraries = [
  { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [\"lib\"] }
]")))
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source
     "libraries = [
  { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [1] }
]"))
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source
     "libraries = [
  { id = \"libm\", name = \"m\", mode = \"dynamic\", search = \"lib\" }
]"))
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source
     "libraries = {
  libm = { name = \"m\", mode = \"dynamic\", search = [] }
}"))
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source
     "libraries = [
  { name = \"m\", mode = \"dynamic\", search = [] }
]"))
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source
     "libraries = [
  { id = \"\", name = \"m\", mode = \"dynamic\", search = [] }
]"))
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source
     "libraries = [
  { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] },
  { id = \"libm\", name = \"n\", mode = \"dynamic\", search = [] }
]"))
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source
     "f = oracle {
  library = \"lib\", symbol = \"f\", abi = \"c\",
  purity = \"pure\", args = \"i64\", result = \"i64\", failure = \"none\"
}")))

(test modules-ffi-validation-errors
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm"
                       "bad: (affine IO) -> affine IO = oracle")
    (modules-write-file root "bad.ffi.ctm"
                       "target = \"native\"
libraries = [ { id = \"lib\", name = \"m\", mode = \"dynamic\", search = [] } ]
bad = oracle {
  library = \"lib\", symbol = \"bad\", abi = \"c\",
  purity = \"pure\", args = [], result = \"unit\", failure = \"none\"
}")
    (modules-write-file root "bad.ctm"
                       "run: (affine IO) -> affine IO = io => bad(io)
export { run }")
    (is (eq :ffi-purity-mismatch
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm"
                       "bad: (Int) -> Int = oracle")
    (modules-write-file root "bad.ffi.ctm"
                       "target = \"native\"
libraries = [ { id = \"lib\", name = \"m\", mode = \"dynamic\", search = [] } ]
bad = oracle {
  library = \"lib\", symbol = \"bad\", abi = \"c\",
  purity = \"effect\", args = [\"i64\"], result = \"i64\", failure = \"runtime-error\"
}")
    (modules-write-file root "bad.ctm"
                       "run: Int = bad(1)
export { run }")
    (is (eq :ffi-purity-mismatch
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm"
                       "Device: Type = oracle
peek: () -> Device = oracle")
    (modules-write-file root "bad.ffi.ctm"
                       "target = \"native\"
libraries = [ { id = \"lib\", name = \"m\", mode = \"dynamic\", search = [] } ]
Device = oracle {
  representation = \"opaque-handle\", table = \"device-handles\"
}
peek = oracle {
  library = \"lib\", symbol = \"peek\", abi = \"c\",
  purity = \"pure\", args = [], result = { handle = \"Device\" },
  failure = \"none\"
}")
    (modules-write-file root "bad.ctm"
                       "sample: () -> Device = () => peek()
export { sample }")
    (is (eq :pure-ffi-handle
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm" "f: (Int) -> Int = oracle")
    (modules-write-file root "bad.ctm" "x: Int = 1")
    (is (eq :missing-ffi-binding
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm" "f: (Int) -> Int = oracle")
    (modules-write-file root "bad.ffi.ctm"
                       "target = \"native\"
libraries = [ { id = \"lib\", name = \"m\", mode = \"dynamic\", search = [] } ]
f = oracle {
  library = \"lib\", symbol = \"f\", abi = \"c\",
  purity = \"pure\", args = [\"i64\"], result = \"i64\", failure = \"none\"
}
extra = oracle {
  library = \"lib\", symbol = \"x\", abi = \"c\",
  purity = \"pure\", args = [\"i64\"], result = \"i64\", failure = \"none\"
}")
    (modules-write-file root "bad.ctm" "x: Int = 1")
    (is (eq :unknown-ffi-binding
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm" "x: Int = 1")
    (modules-write-file root "bad.ctm" "x: Int = 1")
    (is (eq :invalid-declaration
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.ctm" "Device: Type = oracle
x: Int = 1")
    (is (eq :missing-ffi-binding
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.ffi.ctm"
                       "target = \"native\"
libraries = [ { id = \"lib\", name = \"m\", mode = \"dynamic\", search = [] } ]
f = oracle {
  library = \"lib\", symbol = \"f\", abi = \"c\",
  purity = \"pure\", args = [\"i64\"], result = \"i64\", failure = \"none\"
}")
    (modules-write-file root "bad.ctm" "x: Int = 1")
    (is (eq :unknown-ffi-binding
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-osworld-entry-lifecycle
  (let* ((source
           "main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let r = os.start(w0) in
  let @{ io1 = io } = os.print(\"hello\\n\", r.io) in
  os.exit(r.world, io1)")
         (result nil)
         (output
           (with-output-to-string (out)
             (let ((*standard-output* out))
               (setf result (castam:run-source source))))))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 0 (castam::rt-handle-exit-code result)))
    (is (equal (format nil "hello~%") output)))
  (let* ((source
           "showArgs: (List(String), affine IO) -> affine IO
showArgs <- (@Nil, io) => io
          <| (@Cons(s, rest), io) => let @{ io } = os.print(s, io) in showArgs(rest, io)
main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let r = os.start(w0) in
  let io1 = showArgs(r.args, r.io) in
  os.exit(r.world, io1)")
         (result nil)
         (output
           (with-output-to-string (out)
             (let ((*standard-output* out))
               (setf result (castam:run-source source :args '("a" "b")))))))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (equal "ab" output)))
  (let* ((source
           "main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let r = os.start(w0) in
  os.exitFailure(r.world, 3, r.io)")
         (result (castam:run-source source)))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 3 (castam::rt-handle-exit-code result))))
  (is (eq :entry-not-zero-arity
          (modules-diagnostic-code
           (castam:run-source "main: Int -> Int = x => x")))))

(defun modules-format (source)
  (castam::oracle-format-value (castam:run-source source)))

(defun modules-format-project (source)
  (let ((root (modules-temp-directory)))
    (modules-write-file root "main.ctm" source)
    (unwind-protect
         (castam::oracle-format-value
          (castam:run-project root :module "main"))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun modules-check-project-code (source)
  (let ((root (modules-temp-directory)))
    (modules-write-file root "main.ctm" source)
    (unwind-protect
         (modules-diagnostic-code
          (castam:check-project root :module "main"))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test modules-array-literals-and-persistence
  (is (equal "[1, 2, 3]"
             (modules-format
              "main: () -> Array(3, Int) = () => [1, 2, 3]")))
  (is (equal "[]"
             (modules-format
              "main: () -> Array(0, Int) = () => []")))
  (is (equal "11"
             (modules-format-project
              "Arr = import(\"std:array\")
arr: Array(3, Int) = [1, 2, 3]
updated: Array(3, Int) = Arr.modify(arr, 1, 9)
main: () -> Int = () => Arr.at(updated, 1) + Arr.at(arr, 1)")))
  (is (equal "[1, 9, 3]"
             (modules-format-project
              "Arr = import(\"std:array\")
arr: Array(3, Int) = [1, 2, 3]
main: () -> Array(3, Int) = () => Arr.modify(arr, 1, 9)")))
  (is (equal "[4, 5, 6]"
             (modules-format-project
              "Arr = import(\"std:array\")
vec: Vect(3, Int) = [4, 5, 6]
arr: Array(3, Int) = Arr.fromVect(vec)
main: () -> Vect(3, Int) = () => Arr.toVect(arr)")))
  (is (equal "6"
             (modules-format-project
              "Arr = import(\"std:array\")
vec: Vect(3, Int) = [4, 5, 6]
arr: Array(3, Int) = Arr.fromVect(vec)
main: () -> Int = () => Arr.at(arr, 2)")))
  (is (equal "\"some\""
             (modules-format-project
              "Arr = import(\"std:array\")
arr: Array(3, Int) = [1, 2, 3]
describe: Maybe(Int) -> String =
  (@Some(x)) => \"some\"
  <| (@None) => \"none\"
main: () -> String = () => describe(Arr.getAt(arr, 1))")))
  (is (equal "\"none\""
             (modules-format-project
              "Arr = import(\"std:array\")
arr: Array(3, Int) = [1, 2, 3]
describe: Maybe(Int) -> String =
  (@Some(x)) => \"some\"
  <| (@None) => \"none\"
main: () -> String = () => describe(Arr.getAt(arr, 5))")))
  (is (equal "Some([2, 3])"
             (modules-format-project
              "Arr = import(\"std:array\")
arr: Array(3, Int) = [1, 2, 3]
main: () -> Maybe(Array(2, Int)) = () => Arr.slice(arr, 1, 2)")))
  (is (equal "None"
             (modules-format-project
              "Arr = import(\"std:array\")
arr: Array(3, Int) = [1, 2, 3]
main: () -> Maybe(Array(2, Int)) = () => Arr.slice(arr, 2, 2)")))
  (is (eq :type-mismatch
          (modules-diagnostic-code
           (castam:check-source "bad: Array(3, Int) = [1, 2]"))))
  (is (eq :type-mismatch
          (modules-diagnostic-code
           (castam:check-source "bad: Array(3, Int) = [1, 2, 3, 4]"))))
  (is (eq :fin-literal-out-of-bounds
          (modules-check-project-code
           "Arr = import(\"std:array\")
arr: Array(3, Int) = [1, 2, 3]
main: () -> Int = () => Arr.at(arr, 3)"))))

(test modules-int-parse-oracle
  (is (equal "42"
             (modules-format-project
              "I = import(\"std:int\")
describe: Maybe(Int) -> Int =
  (@Some(n)) => n
  <| (@None) => 0
main: () -> Int = () => describe(I.parse(\"42\"))")))
  (is (equal "-7"
             (modules-format-project
              "I = import(\"std:int\")
describe: Maybe(Int) -> Int =
  (@Some(n)) => n
  <| (@None) => 0
main: () -> Int = () => describe(I.parse(\"-7\"))")))
  (is (equal "0"
             (modules-format-project
              "I = import(\"std:int\")
describe: Maybe(Int) -> Int =
  (@Some(n)) => n
  <| (@None) => 0
main: () -> Int = () => describe(I.parse(\"12x\"))")))
  (is (equal "None"
             (modules-format-project
              "I = import(\"std:int\")
main: () -> Maybe(Int) = () => I.parse(\"\")")))
  (is (equal "Some(8)"
             (modules-format-project
              "I = import(\"std:int\")
main: () -> Maybe(Int) = () => I.parse(\"+8\")"))))

(test modules-pure-prng-oracle
  (is (equal "13679457532755275413"
             (modules-format-project
              "Sd @ { Seed } = import(\"std:seed\")
first: { result: Int, seed: Seed } = Sd.next(Sd.fromInt(42))
main: () -> Int = () => first.result")))
  (is (equal "0"
             (modules-format-project
              "Sd @ { Seed } = import(\"std:seed\")
first: { result: Int, seed: Seed } = Sd.next(Sd.fromInt(42))
second: { result: Int, seed: Seed } = Sd.next(Sd.fromInt(42))
main: () -> Int = () => first.result - second.result")))
  (is (equal "2949826092126892291"
             (modules-format-project
              "Sd @ { Seed } = import(\"std:seed\")
first: { result: Int, seed: Seed } = Sd.next(Sd.fromInt(42))
second: { result: Int, seed: Seed } = Sd.next(first.seed)
main: () -> Int = () => second.result")))
  ;; User modules cannot import internal std:primitive.
  (let* ((root (modules-make-project
                "main"
                "P = import(\"std:primitive\")
main: () -> Int = () => P.addInt(1, 2)"))
         (result (unwind-protect
                      (castam:check-project root :module "main")
                   (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
    (is (eq :internal-module (modules-diagnostic-code result)))))

(test modules-os-readline-and-random
  (let* ((input (make-string-input-stream (format nil "line~%")))
         (result nil)
         (output (with-output-to-string (out)
                   (let ((*standard-input* input)
                         (*standard-output* out))
                     (setf result
                           (castam:run-source
                            "render: ReadLine -> String =
  (@Line(line)) => line
  <| (@Eof) => \"<eof>\"
  <| (@Failed(_)) => \"<error>\"
main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let r = os.start(w0) in
  let @{ line = result, io1 = io } = os.readLine(r.io) in
  let text = render(line) in
  let @{ io2 = io } = os.print(text, io1) in
  os.exit(r.world, io2)"))))))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (equal "line" output)))
  (let* ((io (castam::make-rt-io-witness))
         (primitive (castam::lookup-oracle-primitive "std:osReadLine")))
    (flet ((read-line-result (text)
             (let ((*standard-input* (make-string-input-stream text)))
               (let* ((result (castam::apply-oracle-primitive
                               primitive (list io) nil))
                      (slots (castam::rt-record-slots result)))
                 (values (first slots) (second slots))))))
      (multiple-value-bind (value next-io)
          (read-line-result (format nil "line~%"))
        (is (castam::rt-constructor-p value))
        (is (equal "Line" (castam::rt-constructor-name value)))
        (is (equal "line"
                   (castam::rt-string-value
                    (first (castam::rt-constructor-slots value)))))
        (is (castam::rt-io-witness-p next-io)))
      (multiple-value-bind (value next-io)
          (read-line-result (format nil "~%"))
        (is (castam::rt-constructor-p value))
        (is (equal "Line" (castam::rt-constructor-name value)))
        (is (equal ""
                   (castam::rt-string-value
                    (first (castam::rt-constructor-slots value)))))
        (is (castam::rt-io-witness-p next-io)))
      (multiple-value-bind (value next-io)
          (read-line-result "")
        (is (castam::rt-constructor-p value))
        (is (equal "Eof" (castam::rt-constructor-name value)))
        (is (null (castam::rt-constructor-slots value)))
        (is (castam::rt-io-witness-p next-io)))))
  (let* ((io (castam::make-rt-io-witness))
         (primitive (castam::lookup-oracle-primitive "std:osRandomInt"))
         (result (castam::apply-oracle-primitive
                  primitive
                  (list (castam::make-rt-integer :value 1)
                        (castam::make-rt-integer :value 5)
                        io)
                  nil))
         (slots (castam::rt-record-slots result)))
    (is (= 2 (length slots)))
    (is (castam::rt-integer-p (first slots)))
    (is (<= 1 (castam::rt-integer-value (first slots)) 5))
    (is (castam::rt-io-witness-p (second slots)))))

(test modules-ffi-runtime-call
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "calc.d.ctm" "cSqrt: (Float) -> Float = oracle")
    (modules-write-file root "calc.ffi.ctm"
                       "target = \"native\"
libraries = [ { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] } ]
cSqrt = oracle {
  library = \"libm\", symbol = \"sqrt\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}")
    (modules-write-file root "calc.ctm"
                       "sqrt: (Float) -> Float = x => cSqrt(x)
export { sqrt }")
    (modules-write-file root "main.ctm"
                       "import(\"calc\")
main: () -> Float = () => sqrt(16.0)")
    (let ((value (castam:run-project root :module "main")))
      (is (castam::rt-float-p value))
      (is (= 4.0d0 (castam::rt-float-value value))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "calc.d.ctm" "cSqrt: (Float) -> Float")
    (modules-write-file root "calc.ffi.ctm"
                       "target = \"native\"
libraries = [ { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] } ]
cSqrt = oracle {
  library = \"libm\", symbol = \"sqrt\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}")
    (modules-write-file root "calc.ctm"
                       "cSqrt = oracle
sqrt: (Float) -> Float = x => cSqrt(x)
export { sqrt }")
    (modules-write-file root "main.ctm"
                       "import(\"calc\")
main: () -> Float = () => sqrt(25.0)")
    (let ((value (castam:run-project root :module "main")))
      (is (castam::rt-float-p value))
      (is (= 5.0d0 (castam::rt-float-value value))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "calc.d.ctm" "cSqrt: (Float) -> Float
cSqrt = oracle")
    (modules-write-file root "calc.ffi.ctm"
                       "target = \"native\"
libraries = [ { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] } ]
cSqrt = oracle {
  library = \"libm\", symbol = \"sqrt\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}")
    (modules-write-file root "calc.ctm"
                       "sqrt: (Float) -> Float = x => cSqrt(x)
export { sqrt }")
    (modules-write-file root "main.ctm"
                       "import(\"calc\")
main: () -> Float = () => sqrt(36.0)")
    (let ((value (castam:run-project root :module "main")))
      (is (castam::rt-float-p value))
      (is (= 6.0d0 (castam::rt-float-value value))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm" "cNope: (Float) -> Float = oracle")
    (modules-write-file root "bad.ffi.ctm"
                       "target = \"native\"
libraries = [ { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] } ]
cNope = oracle {
  library = \"libm\", symbol = \"no_such_symbol\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}")
    (modules-write-file root "bad.ctm"
                       "nope: (Float) -> Float = x => cNope(x)
export { nope }")
    (modules-write-file root "main.ctm"
                       "import(\"bad\")
main: () -> Float = () => nope(1.0)")
    (is (eq :unknown-foreign-symbol
            (modules-diagnostic-code
             (castam:run-project root :module "main"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-oracle-in-ctm-flat-and-dotted-ffi-rejected
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "geo.ctm"
                        "Point = newtype Int
cSqrtPoint: (Float) -> Float = oracle
cSqrt: (Float) -> Float = oracle
sqrtPoint: (Float) -> Float = x => cSqrtPoint(x)
sqrt: (Float) -> Float = x => cSqrt(x)
export { Point, sqrtPoint, sqrt }")
    (modules-write-file root "geo.ffi.ctm"
                        "target = \"native\"
libraries = [ { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] } ]
cSqrtPoint = oracle {
  library = \"libm\", symbol = \"sqrt\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}
cSqrt = oracle {
  library = \"libm\", symbol = \"sqrt\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}")
    (modules-write-file root "main.ctm"
                        "import(\"geo\")
main: () -> Float = () => sqrtPoint(16.0) + sqrt(9.0)")
    (let ((value (castam:run-project root :module "main")))
      (is (castam::rt-float-p value))
      (is (= 7.0d0 (castam::rt-float-value value))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "ns.d.ctm"
                        "Point = newtype Int
cSqrtPoint: (Float) -> Float = oracle")
    (modules-write-file root "ns.ffi.ctm"
                        "target = \"native\"
libraries = [ { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] } ]
cSqrtPoint = oracle {
  library = \"libm\", symbol = \"sqrt\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}")
    (modules-write-file root "ns.ctm"
                        "sqrtPoint: (Float) -> Float = x => cSqrtPoint(x)
export { sqrtPoint }")
    (is (castam::checked-program-p
         (castam:check-project root :module "ns")))
    (uiop:delete-directory-tree root :validate t
                                :if-does-not-exist :ignore))
  (signals castam::parser-error
    (castam::parse-ffi-manifest-source
     "target = \"native\"
libraries = [ { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] } ]
Point.cSqrtPoint = oracle {
  library = \"libm\", symbol = \"sqrt\", abi = \"c\",
  purity = \"pure\", args = [\"f64\"], result = \"f64\", failure = \"none\"
}")))

(test modules-impl-export-import-and-diamond
  (let* ((root
           (modules-make-project
            "color"
            "Color = choice { Red, Blue }
impl Eq(Color) = {
  eq = (@Red, @Red) => True
    <| (@Blue, @Blue) => True
    <| _ => False
}
export { Color }"
            "withimpl"
            "import(\"color\")
import impl \"color\"
r: Color = Red
main: () -> Bool = () => eq(r, r)"
            "withoutimpl"
            "import(\"color\")
r: Color = Red
main: () -> Bool = () => eq(r, r)"
            "left"
            "import(\"color\")
import impl \"color\"
export impl \"color\""
            "right"
            "import(\"color\")
import impl \"color\"
export impl \"color\""
            "diamond"
            "import(\"color\")
import impl \"left\"
import impl \"right\"
r: Color = Red
main: () -> Bool = () => eq(r, r)"))
         (with-value (castam:run-project root :module "withimpl"))
         (without-result (castam:check-project root :module "withoutimpl"))
         (diamond-value (castam:run-project root :module "diamond")))
    (is (castam::rt-constructor-p with-value))
    (is (equal castam::*true-constructor-name*
               (castam::rt-constructor-name with-value)))
    (is (eq :no-instance (modules-diagnostic-code without-result)))
    (is (castam::rt-constructor-p diamond-value))
    (is (equal castam::*true-constructor-name*
               (castam::rt-constructor-name diamond-value)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root
           (modules-make-project
            "color"
            "Color = choice { Red }
export { Color }"
            "a"
            "import(\"color\")
impl Eq(Color) = { eq = (_, _) => True }"
            "b"
            "import(\"color\")
impl Eq(Color) = { eq = (_, _) => False }"
            "main"
            "import(\"color\")
import impl \"a\"
import impl \"b\"
r: Color = Red
main: () -> Bool = () => eq(r, r)"))
         (result (castam:check-project root :module "main")))
    (is (eq :overlapping-instance (modules-diagnostic-code result)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  ;; Cross-package orphan impl is rejected even when private, while same-package
  ;; split-file impl (tested above) remains allowed.
  (let* ((root (modules-temp-directory)))
    (unwind-protect
         (progn
           (modules-write-file root "project.ctm"
                               "export {
  name = \"app\",
  root = \".\",
  lib = [{ name = \"util\", path = \"vendor/util\" }]
}")
           (modules-write-file root "vendor/util/project.ctm"
                               "export {
  name = \"util\",
  root = \".\"
}")
           (modules-write-file root "vendor/util/tag.ctm"
                               "Tag = choice { T1, T2 }
export { Tag }")
           (modules-write-file root "main.ctm"
                               "import(\"util:tag\")
impl Eq(Tag) = { eq = (_, _) => True }
main: () -> Bool = () => eq(T1, T2)
export { main }")
           (let ((result (castam:check-project root)))
             (is (eq :orphan-instance (modules-diagnostic-code result)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test modules-impl-export-errors
  (let* ((root
           (modules-make-project
            "color"
            "Color = choice { Red }
export { Color }"
            "bad"
            "export impl \"color\""))
         (result (castam:check-project root :module "bad")))
    (is (eq :impl-not-imported (modules-diagnostic-code result)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root
           (modules-make-project
            "bad"
            "Color = choice { Red }
export { Color }
x: Int = 1")))
    (is (eq :export-not-last
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-generic-impl-export
  (let* ((root
           (modules-make-project
            "box"
            "Box = (A: Type) => choice { Boxed(A) }
impl <A: Type | Eq(A)> Eq(Box(A)) = {
  eq = (@Boxed(x), @Boxed(y)) => eq(x, y)
}
export { Box }"
            "main"
            "import(\"box\")
import impl \"box\"
b: Box(Int) = Boxed(1)
main: () -> Bool = () => eq(b, b)"))
         (value (castam:run-project root :module "main")))
    (is (castam::rt-constructor-p value))
    (is (equal castam::*true-constructor-name* (castam::rt-constructor-name value)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-project-manifest-evaluation-and-search-roots
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "meta.ctm"
                       "IntMod = import(\"std:int\")
flag: String = \"demo\"
count: Int = let @Some(n) = IntMod.parse(\"7\") else 0 in n
export { flag, count }")
    (modules-write-file root "project.ctm"
                       "@{ flag, count } = import(\"meta\")
export {
  name = flag,
  root = \"proj\",
  lib = [{ name = \"lib\", path = \"lib\" }],
  main = if count == 7 then \"src/main.ctm\" else \"missing.ctm\",
  entry = \"main\"
}")
    (modules-write-file root "proj/src/main.ctm"
                       "import(\"lib:util\")
main: () -> Int = () => double(21)
export { main }")
    (modules-write-file root "proj/lib/util.ctm"
                       "double: Int -> Int = x => x * 2
export { double }")
    (let ((value (castam:run-project root)))
      (is (castam::rt-integer-p value))
      (is (= 42 (castam::rt-integer-value value))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "project.ctm"
                       "export { main = \"main.ctm\" }")
    (modules-write-file root "main.ctm"
                       "main: () -> Int = () => 5
export main")
    (let ((value (castam:run-project root)))
      (is (castam::rt-integer-p value))
      (is (= 5 (castam::rt-integer-value value))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-project-manifest-errors
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "project.ctm"
                       "export { root = \"proj\", lib = [{ name = \"lib\", path = \"lib\" }], main = \"src/main.ctm\", entry = \"main\" }")
    (modules-write-file root "proj/src/main.ctm"
                       "main: () -> Int = () => 1
other: () -> Int = () => 2
export { main }")
    (is (eq :entry-not-found
            (modules-diagnostic-code
             (castam:run-project root :entry "other"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "project.ctm"
                       "export { root = \"proj\" }")
    (is (eq :missing-main
            (modules-diagnostic-code (castam:run-project root))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "project.ctm"
                       "export { unknown = \"x\" }")
    (is (eq :invalid-project-manifest
            (modules-diagnostic-code (castam:check-project root))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "project.ctm"
                       "export { root = \"../outside\" }")
    (is (eq :invalid-project-manifest
            (modules-diagnostic-code (castam:check-project root))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "project.ctm"
                       "import(\"only\")
export { main = \"main.ctm\" }")
    (modules-write-file root "lib/only.ctm"
                       "x: Int = 1
export { x }")
    (modules-write-file root "main.ctm"
                       "main: () -> Int = () => 1
export main")
    (is (eq :module-not-found
            (modules-diagnostic-code (castam:run-project root))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-multimodule-hello-world-and-pure-model
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "project.ctm"
                       "export { main = \"main.ctm\", entry = \"main\" }")
    (modules-write-file root "hello.ctm"
                       "message: String = \"Hello, Castam!\\n\"
export { message }")
    (modules-write-file root "main.ctm"
                       "import(\"hello\")
main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let r = os.start(w0) in
  let @{ io1 = io } = os.print(message, r.io) in
  os.exit(r.world, io1)
export { main }")
    (let ((result nil))
      (let ((output
              (with-output-to-string (out)
                (let ((*standard-output* out))
                  (setf result (castam:run-project root))))))
        (is (castam::rt-handle-p result))
        (is (eq :done (castam::rt-handle-state result)))
        (is (equal (format nil "Hello, Castam!~%") output))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root
           (modules-make-project
            "machine"
            "State = choice { Idle, Running, Done }
Event = choice { Start, Finish }
step: (State, Event) -> State
step <- (@Idle, @Start) => Running
     <| (@Running, @Finish) => Done
     <| (s, _) => s
run: List(Event) -> State
run <- (@Nil) => Idle
    <| (@Cons(e, rest)) => step(run(rest), e)
export { State, Event, step, run }"
            "main"
            "import(\"machine\")
final: State = step(step(Idle, Start), Finish)
describe: State -> String =
  (@Idle) => \"idle\"
  <| (@Running) => \"running\"
  <| (@Done) => \"done\"
main: () -> String = () => describe(final)"))
         (value (castam:run-project root :module "main")))
    (is (castam::rt-string-p value))
    (is (equal "done" (castam::rt-string-value value)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(defun modules-device-project (root)
  (modules-write-file
   root "device.d.ctm"
   "Device: Type = oracle
deviceOpen: (String, affine IO) -> { device: linear Device, io: affine IO } = oracle
deviceClose: (linear Device, affine IO) -> affine IO = oracle")
  (modules-write-file
   root "device.ffi.ctm"
   "target = \"native\"
libraries = [
  { id = \"devicelib\", name = \"mydevice\", mode = \"dynamic\", search = [] }
]
Device = oracle {
  representation = \"opaque-handle\",
  table = \"device-handles\",
  cleanup = \"deviceClose\"
}
deviceOpen = oracle {
  library = \"devicelib\", symbol = \"device_open\", abi = \"c\",
  purity = \"effect\", args = [\"utf8-string\"],
  result = { handle = \"Device\" }, failure = \"runtime-error\"
}
deviceClose = oracle {
  library = \"devicelib\", symbol = \"device_close\", abi = \"c\",
  purity = \"effect\", args = [{ handle = \"Device\" }],
  result = \"unit\", failure = \"runtime-error\"
}")
  (modules-write-file
   root "device.ctm"
   "openDevice: (String, affine IO) -> { device: linear Device, io: affine IO }
openDevice = (path, io) => deviceOpen(path, io)
closeDevice: (linear Device, affine IO) -> affine IO
closeDevice = (device, io) => deviceClose(device, io)
export { Device, openDevice, closeDevice }")
  (modules-write-file
   root "main.ctm"
   "import(\"device\")
main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let @{ dev = device, io1 = io } = openDevice(\"dev\", io0) in
  let io2 = closeDevice(dev, io1) in
  os.exitWithCode(w1, 0, io2)"))

(test modules-effect-ffi-runtime-adapter
  (let* ((root (modules-temp-directory))
         (castam::*foreign-effect-adapters* (make-hash-table :test #'equal))
         (opened nil)
         (closed nil))
    (modules-device-project root)
    (castam::register-foreign-effect-adapter
     "devicelib" "device_open"
     (lambda (path)
       (setf opened path)
       (format nil "handle:~A" path)))
    (castam::register-foreign-effect-adapter
     "devicelib" "device_close"
     (lambda (handle)
       (setf closed handle)
       t))
    (let ((result (castam:run-project root :module "main")))
      (is (castam::rt-handle-p result))
      (is (eq :done (castam::rt-handle-state result)))
      (is (= 0 (castam::rt-handle-exit-code result)))
      (is (equal "dev" opened))
      (is (equal (list :handle "Device" :token "handle:dev") closed)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-effect-ffi-runtime-errors
  (let* ((root (modules-temp-directory))
         (castam::*foreign-effect-adapters* (make-hash-table :test #'equal)))
    (modules-device-project root)
    (is (eq :missing-effect-adapter
            (modules-diagnostic-code
             (castam:run-project root :module "main"))))
    (castam::register-foreign-effect-adapter
     "devicelib" "device_open"
     (lambda (path)
       (declare (ignore path))
       (error "device backend unavailable")))
    (is (eq :foreign-call-failed
            (modules-diagnostic-code
             (castam:run-project root :module "main"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let ((binding
          (list :library "lib"
                :symbol "bad"
                :abi "c"
                :purity "effect"
                :args (list (list :handle "Device"))
                :result "unit"
                :failure "runtime-error"
                :token-args '((1 . "IO"))
                :result-layout '(:kind :value))))
    (let ((castam::*foreign-effect-adapters* (make-hash-table :test #'equal)))
      (castam::register-foreign-effect-adapter
       "lib" "bad" (lambda (argument) (declare (ignore argument)) t))
      (is (eq :ffi-effect-token-mismatch
              (modules-runtime-error-code
               (lambda ()
                 (castam::apply-foreign-oracle
                  (castam::make-rt-foreign :id "m:bad" :binding binding)
                  (list (castam::make-rt-integer :value 1))
                  nil)))))
      (is (eq :ffi-handle-mismatch
              (modules-runtime-error-code
               (lambda ()
                 (castam::apply-foreign-oracle
                  (castam::make-rt-foreign :id "m:bad" :binding binding)
                  (list (castam::make-rt-integer :value 1)
                        (castam::make-rt-io-witness))
                  nil)))))))
  (let ((pure-binding
          (list :library "lib"
                :symbol "sqrt"
                :abi "c"
                :purity "pure"
                :args '("i64")
                :result "i64"
                :failure "none")))
    (is (eq :ffi-effect-token-mismatch
            (modules-runtime-error-code
             (lambda ()
               (castam::apply-foreign-oracle
                (castam::make-rt-foreign :id "m:pure" :binding pure-binding)
                (list (castam::make-rt-io-witness))
                nil)))))))

(test modules-ffi-is-rejected-in-type-level-computation
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "bad.d.ctm"
                       "bad: (Nat, affine IO) -> Nat = oracle")
    (modules-write-file
     root "bad.ffi.ctm"
     "target = \"native\"
libraries = [ { id = \"lib\", name = \"m\", mode = \"dynamic\", search = [] } ]
bad = oracle {
  library = \"lib\", symbol = \"bad\", abi = \"c\",
  purity = \"effect\", args = [\"i64\"], result = \"i64\", failure = \"runtime-error\"
}")
    (modules-write-file
     root "bad.ctm"
     "useBad: (io: affine IO, v: Vect(bad(1, io), Int)) -> Vect(bad(1, io), Int)
useBad = (io, v) => v
export { useBad }")
    (is (eq :impure-in-type
            (modules-diagnostic-code
             (castam:check-project root :module "bad"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  (let* ((root (modules-temp-directory)))
    (modules-write-file root "pureop.d.ctm"
                       "pureOp: (Nat) -> Nat = oracle")
    (modules-write-file
     root "pureop.ffi.ctm"
     "target = \"native\"
libraries = [ { id = \"lib\", name = \"m\", mode = \"dynamic\", search = [] } ]
pureOp = oracle {
  library = \"lib\", symbol = \"pure_op\", abi = \"c\",
  purity = \"pure\", args = [\"i64\"], result = \"i64\", failure = \"none\"
}")
    (modules-write-file
     root "pureop.ctm"
     "usePure: (v: Vect(pureOp(1), Int)) -> Vect(pureOp(1), Int)
usePure = v => v
export { usePure }")
    (is (eq :non-total-in-type
            (modules-diagnostic-code
             (castam:check-project root :module "pureop"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-export-projection-implicit-dictionaries
  (let* ((root
           (modules-make-project
            "projected"
            "M = import(\"std:heap\")
main: () -> Maybe(Int) = () => M.head<Int>(M.empty<Int>())"
            "inserted"
            "M = import(\"std:heap\")
main: () -> List(Int) = () =>
  M.toList<Int>(M.insert<Int>(M.insert<Int>(M.empty<Int>(), 1), 2))"
            "fromlist"
            "M = import(\"std:heap\")
main: () -> Maybe(Int) = () => M.head<Int>(M.fromList<Int>([3, 3, 1]))"
            "destructured"
            "@{ head, empty } = import(\"std:heap\")
main: () -> Maybe(Int) = () => head<Int>(empty<Int>())"
            "opened"
            "@ = import(\"std:heap\")
main: () -> Maybe(Int) = () => head<Int>(empty<Int>())"))
         (format-result
           (lambda (module)
             (let ((result (castam:run-project root :module module)))
               (if (castam::diagnostic-p result)
                   (list :diagnostic
                         (castam::diagnostic-code result)
                         (castam::diagnostic-message result))
                   (castam::oracle-format-value result))))))
    (is (equal "None" (funcall format-result "projected")))
    (is (equal "[1, 2]" (funcall format-result "inserted")))
    (is (equal "Some(1)" (funcall format-result "fromlist")))
    (is (equal "None" (funcall format-result "destructured")))
    (is (equal "None" (funcall format-result "opened")))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-ensures-contracts-cross-module-and-orphan
  (let* ((root
           (modules-make-project
            "lib"
            "myRevAcc: <A: Type>(List(A), List(A)) -> List(A)
myRevAcc <- <A: Type>(
  (@Nil, acc) => acc
  <| (@Cons(x, xs), acc) => myRevAcc<A>(xs, Cons(x, acc))
)

myRev: <A: Type>(xs: List(A)) -> List(A)
myRev = <A: Type>(xs) => myRevAcc<A>(xs, Nil)

proof myRev = {
  ensures: Equal(length(result), length(xs)) = revLen
} where {
  revAccLen: <A: Type>(xs: List(A), acc: List(A)) -> Equal(length(myRevAcc<A>(xs, acc)), plus(length(xs), length(acc)))
  revAccLen <- <A: Type>(
    (@Nil, acc) => Refl
    <| (@Cons(x, xs), acc) =>
      trans(revAccLen<A>(xs, Cons(x, acc)), plusS(length(xs), length(acc)))
  )

  revLen: <A: Type>(xs: List(A)) -> Equal(length(myRev<A>(xs)), length(xs))
  revLen = <A: Type>(xs) =>
    trans(revAccLen<A>(xs, Nil), plusZRight(length(xs)))
}

export { myRev }"
            "consumer_proj"
            "L = import(\"lib\")
SameLen: <A: Type>(List(A)) -> Type
SameLen = <A: Type>(orig) => choice {
  MkSameLen(items: List(A)) proof { Equal(length(items), length(orig)) }
}
wrap: <A: Type>(xs: List(A)) -> SameLen<A>(xs)
wrap = <A: Type>(xs) => MkSameLen(L.myRev<A>(xs))
main: () -> Nat = () =>
  wrap<Int>([1, 2, 3]) |> ((@MkSameLen(items)) => length(items))"
            "consumer_dest"
            "@{ myRev } = import(\"lib\")
SameLen: <A: Type>(List(A)) -> Type
SameLen = <A: Type>(orig) => choice {
  MkSameLen(items: List(A)) proof { Equal(length(items), length(orig)) }
}
wrap: <A: Type>(xs: List(A)) -> SameLen<A>(xs)
wrap = <A: Type>(xs) =>
  let ys = myRev<A>(xs) in
  MkSameLen(ys)
main: () -> Nat = () =>
  wrap<Int>([1, 2, 3]) |> ((@MkSameLen(items)) => length(items))"
            "consumer_open"
            "import(\"lib\")
SameLen: <A: Type>(List(A)) -> Type
SameLen = <A: Type>(orig) => choice {
  MkSameLen(items: List(A)) proof { Equal(length(items), length(orig)) }
}
wrap: <A: Type>(xs: List(A)) -> SameLen<A>(xs)
wrap = <A: Type>(xs) => MkSameLen(myRev<A>(xs))
main: () -> Nat = () =>
  wrap<Int>([1, 2, 3]) |> ((@MkSameLen(items)) => length(items))"
            "orphan"
            "import(\"lib\")
proof myRev = {
  ensures: Equal(result, myRev<A>(xs)) = Refl
}"))
         (format-result
           (lambda (module)
             (let ((result (castam:run-project root :module module)))
               (if (castam::diagnostic-p result)
                   (list :diagnostic
                         (castam::diagnostic-code result)
                         (castam::diagnostic-message result))
                   (castam::oracle-format-value result))))))
    (is (equal "3" (funcall format-result "consumer_proj")))
    (is (equal "3" (funcall format-result "consumer_dest")))
    (is (equal "3" (funcall format-result "consumer_open")))
    (is (eq :orphan-proof-block
            (modules-diagnostic-code
             (castam:check-project root :module "orphan"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
  ;; .d.ctm declaration file rejects proof blocks
  (let ((root (modules-temp-directory)))
    (modules-write-file root "baddecl.d.ctm"
                        "f: (n: Nat) -> Nat
proof f = { ensures: Equal(result, n) = Refl }")
    (modules-write-file root "baddecl.ctm"
                        "f = (n) => n
export { f }")
    (is (eq :invalid-declaration
            (modules-diagnostic-code
             (castam:check-project root :module "baddecl"))))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test modules-lib-colon-path-and-validation
  (let* ((root (modules-temp-directory)))
    (unwind-protect
         (progn
           (modules-write-file root "ok.ctm"
                               "M = import(\"std:map\")
main: () -> Bool = () => M.isEmpty<Int, Int>(M.empty<Int, Int>())")
           (let ((value (castam:run-project root :module "ok")))
             (is (castam::rt-constructor-p value))
             (is (equal castam::*true-constructor-name*
                        (castam::rt-constructor-name value))))
           (dolist (spec '("std/map"))
             (modules-write-file root "bad_std.ctm"
                                 (format nil "import(~S)~%main: () -> Int = () => 1" spec))
             (is (eq :module-not-found
                     (modules-diagnostic-code
                      (castam:check-project root :module "bad_std")))))
           (modules-write-file root "prelude_bad.ctm"
                               "import(\"std:prelude\")
main: () -> Int = () => 1")
           (is (eq :reserved-module-name
                   (modules-diagnostic-code
                    (castam:check-project root :module "prelude_bad"))))
           (dolist (spec '(":a" "std:" "a:b:c" "bad/name:a" "bad name:a" "a::b" "lib:/abs" "lib:../x"))
             (modules-write-file root "malformed.ctm"
                                 (format nil "import(~S)~%main: () -> Int = () => 1" spec))
             (is (eq :invalid-module-path
                     (modules-diagnostic-code
                      (castam:check-project root :module "malformed")))
                 (format nil "expected :invalid-module-path for ~S" spec))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test modules-project-manifest-lib-schema-and-validation
  (let* ((root (modules-temp-directory)))
    (unwind-protect
         (progn
           (modules-write-file root "project.ctm"
                               "export {
  name = \"app\",
  root = \".\",
  lib = [
    { name = \"json\", path = \"vendor/json\" },
    { name = \"extra\", path = \"vendor/extra\" },
    { name = \"ghost\", path = \"vendor/ghost\" }
  ],
  main = \"src/main.ctm\",
  entry = \"main\"
}")
           (modules-write-file root "vendor/json/parser.ctm"
                               "answer: () -> Int = () => 40
export { answer }")
           (modules-write-file root "vendor/extra/num.ctm"
                               "two: Int = 2
export { two }")
           (modules-write-file root "src/main.ctm"
                               "J = import(\"json:parser\")
E = import(\"extra:num\")
main: () -> Int = () => J.answer() + E.two
export { main }")
           (let ((value (castam:run-project root)))
             (is (castam::rt-integer-p value))
             (is (= 42 (castam::rt-integer-value value))))
           ;; Also verify reversed field order { path, name } in project.ctm lib
           (modules-write-file root "project.ctm"
                               "export {
  name = \"app\",
  root = \".\",
  lib = [
    { path = \"vendor/json\", name = \"json\" },
    { path = \"vendor/extra\", name = \"extra\" }
  ],
  main = \"src/main.ctm\",
  entry = \"main\"
}")
           (let ((value (castam:run-project root)))
             (is (castam::rt-integer-p value))
             (is (= 42 (castam::rt-integer-value value))))
           (modules-write-file root "project.ctm"
                               "export {
  name = \"app\",
  root = \".\",
  lib = [
    { name = \"json\", path = \"vendor/json\" },
    { name = \"ghost\", path = \"vendor/ghost\" }
  ],
  main = \"src/main.ctm\",
  entry = \"main\"
}")
           (modules-write-file root "src/use_ghost.ctm"
                               "import(\"ghost:missing\")
main: () -> Int = () => 0")
           (is (eq :module-not-found
                   (modules-diagnostic-code
                    (castam:check-project root :module "src/use_ghost")))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (dolist (manifest
           '("export { name = \"app\", lib = [\"vendor/json\"], main = \"main.ctm\" }"
             "export { name = \"app\", lib = [{ path = \"vendor/json\" }], main = \"main.ctm\" }"
             "export { name = \"app\", lib = [{ name = \"json\" }], main = \"main.ctm\" }"
             "export { name = \"app\", lib = [{ name = \"json\", path = \"vendor/json\", extra = \"x\" }], main = \"main.ctm\" }"
             "export { name = \"app\", lib = [{ name = \"json\", path = \"a\" }, { name = \"json\", path = \"b\" }], main = \"main.ctm\" }"
             "export { name = \"app\", lib = [{ name = \"std\", path = \"vendor/std\" }], main = \"main.ctm\" }"
             "export { name = \"app\", lib = [{ name = \"app\", path = \"vendor/app\" }], main = \"main.ctm\" }"
             "export { name = \"app\", lib = [{ name = \"bad/name\", path = \"vendor/bad\" }], main = \"main.ctm\" }"
             "export { name = \"app\", lib = [{ name = \"json\", path = \"../outside\" }], main = \"main.ctm\" }"
             "export { name = \"app\", lib = [{ name = \"json\", path = \"/tmp\" }], main = \"main.ctm\" }"
             "MyEmpty = choice { Nil }
badLib: MyEmpty = Nil
export { name = \"app\", lib = badLib, main = \"main.ctm\" }"
             "badLib: List(Int) = Nil
export { name = \"app\", lib = badLib, main = \"main.ctm\" }"
             "MyList: (A: Type) -> Type = (A: Type) => List(A)
badLib: MyList(Int) = Nil
export { name = \"app\", lib = badLib, main = \"main.ctm\" }"))
    (let ((root (modules-temp-directory)))
      (unwind-protect
           (progn
             (modules-write-file root "project.ctm" manifest)
             (modules-write-file root "main.ctm" "main: () -> Int = () => 1")
             (is (eq :invalid-project-manifest
                     (modules-diagnostic-code (castam:check-project root)))
                 (format nil "expected :invalid-project-manifest for ~A" manifest)))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
  ;; Valid empty List({ name: String, path: String }) via direct annotation and type-level function
  (dolist (manifest
           '("emptyDeps: List({ name: String, path: String }) = []
export { name = \"app\", lib = emptyDeps, main = \"main.ctm\", entry = \"main\" }"
             "Dep = { name: String, path: String }
MyList: (A: Type) -> Type = (A: Type) => List(A)
emptyDeps: MyList(Dep) = Nil
export { name = \"app\", lib = emptyDeps, main = \"main.ctm\", entry = \"main\" }"))
    (let ((root (modules-temp-directory)))
      (unwind-protect
           (progn
             (modules-write-file root "project.ctm" manifest)
             (modules-write-file root "main.ctm" "main: () -> Int = () => 7
export { main }")
             (let ((value (castam:run-project root)))
               (is (castam::rt-integer-p value))
               (is (= 7 (castam::rt-integer-value value)))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(test modules-self-qualified-diamond-and-impl-dedup
  (let* ((root (modules-temp-directory)))
    (unwind-protect
         (progn
           (modules-write-file root "project.ctm"
                               "export { name = \"demo\", root = \".\", main = \"src/main.ctm\", entry = \"main\" }")
           (modules-write-file root "src/a.ctm"
                               "Tag = choice { MkTag }
impl Eq(Tag) = {
  eq = (@MkTag, @MkTag) => True
}
val: Int = 10
export { Tag, val }")
           (modules-write-file root "src/b.ctm"
                               "import(\"src/a\")
import impl \"src/a\"
export { val }
export impl \"src/a\"")
           (modules-write-file root "src/c.ctm"
                               "import(\"demo:src/a\")
import impl \"src/a\"
useTag: Tag -> Bool = t => eq(t, t)
export { useTag }
export impl \"demo:src/a\"")
           (modules-write-file root "src/main.ctm"
                               "A1 = import(\"src/a\")
A2 = import(\"demo:src/a\")
import(\"src/a\")
import impl \"src/a\"
import impl \"demo:src/a\"
import(\"src/b\")
import impl \"src/b\"
import(\"src/c\")
import impl \"src/c\"
checkSame: (A1.Tag, A2.Tag) -> Bool = (x, y) => eq(x, y)
main: () -> Bool = () =>
  if checkSame(MkTag, MkTag) then useTag(MkTag) else False
export { main }")
           (let* ((checked (castam:check-project root :module "src/main"))
                  (runtime-ids
                    (when (castam::checked-program-p checked)
                      (mapcar #'castam::core-definition-id
                              (castam::checked-program-runtime-definitions checked))))
                  (value (castam:run-project root))
                  (self-checked (castam:check-project root :module "demo:src/main"))
                  (self-value (castam:run-project root :module "demo:src/main")))
             (is (castam::checked-program-p checked))
             (is (= 1 (count "src/a:$export" runtime-ids :test #'string=)))
             (is (= 1 (count "src/a:val" runtime-ids :test #'string=)))
             (is (castam::rt-constructor-p value))
             (is (equal castam::*true-constructor-name*
                        (castam::rt-constructor-name value)))
             (is (castam::checked-program-p self-checked))
             (is (castam::rt-constructor-p self-value))
             (is (equal castam::*true-constructor-name*
                        (castam::rt-constructor-name self-value))))
           ;; Verify target module bypasses cache when invoked via self-qualified spec
           (let ((castam::*module-analysis-cache-hits* 0)
                 (castam::*module-analysis-cache-misses* 0))
             (is (castam::checked-program-p
                  (castam:check-project root :module "demo:src/main")))
             (is (plusp castam::*module-analysis-cache-misses*)))
           ;; Cycle across bare and self-qualified specs is detected
           (modules-write-file root "src/cyca.ctm"
                               "import(\"demo:src/cycb\")
x: Int = 1")
           (modules-write-file root "src/cycb.ctm"
                               "import(\"src/cyca\")
y: Int = 2")
           (is (eq :module-cycle
                   (modules-diagnostic-code
                    (castam:check-project root :module "src/cyca")))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test modules-private-lib-isolation-and-nested-collision
  (let* ((root (modules-temp-directory)))
    (unwind-protect
         (progn
           (modules-write-file root "project.ctm"
                               "export {
  name = \"app\",
  root = \".\",
  lib = [
    { name = \"bar\", path = \"vendor/bar\" },
    { name = \"baz\", path = \"vendor/baz\" }
  ],
  main = \"main.ctm\",
  entry = \"main\"
}")
           (modules-write-file root "vendor/bar/project.ctm"
                               "export {
  name = \"bar-real\",
  root = \".\",
  lib = [{ name = \"util\", path = \"vendor/util\" }]
}")
           (modules-write-file root "vendor/bar/vendor/util/helper.ctm"
                               "Tag = choice { BarTag }
impl Eq(Tag) = { eq = (@BarTag, @BarTag) => True }
num: Int = 10
export { Tag, num }")
           (modules-write-file root "vendor/bar/inner.ctm"
                               "bonus: Int = 1
export { bonus }")
           (modules-write-file root "vendor/bar/api.ctm"
                               "import(\"util:helper\")
import impl \"util:helper\"
import(\"bar-real:inner\")
sameTag: (Tag, Tag) -> Bool = (a, b) => eq(a, b)
getBar: () -> Int = () => if sameTag(BarTag, BarTag) then num + bonus else 0
export { Tag, getBar }
export impl \"util:helper\"")
           (modules-write-file root "vendor/baz/project.ctm"
                               "export {
  name = \"baz\",
  root = \".\",
  lib = [{ name = \"util\", path = \"vendor/util\" }]
}")
           (modules-write-file root "vendor/baz/vendor/util/helper.ctm"
                               "Tag = choice { BazTag }
impl Eq(Tag) = { eq = (@BazTag, @BazTag) => True }
num: Int = 20
export { Tag, num }")
           (modules-write-file root "vendor/baz/api.ctm"
                               "import(\"util:helper\")
import impl \"util:helper\"
sameTag: (Tag, Tag) -> Bool = (a, b) => eq(a, b)
getBaz: () -> Int = () => if sameTag(BazTag, BazTag) then num else 0
export { Tag, getBaz }
export impl \"util:helper\"")
           (modules-write-file root "main.ctm"
                               "B = import(\"bar:api\")
import impl \"bar:api\"
Baz = import(\"baz:api\")
import impl \"baz:api\"
main: () -> Int = () => B.getBar() + Baz.getBaz()
export { main }")
           (let* ((checked (castam:check-project root))
                  (ids (when (castam::checked-program-p checked)
                         (mapcar #'castam::core-definition-id
                                 (castam::checked-program-runtime-definitions checked))))
                  (value (castam:run-project root)))
             (is (castam::checked-program-p checked))
             (is (find "vendor/bar/vendor/util:helper:Tag" ids :test #'string=))
             (is (find "vendor/baz/vendor/util:helper:Tag" ids :test #'string=))
             (is (castam::rt-integer-p value))
             (is (= 31 (castam::rt-integer-value value))))
           ;; Main project cannot see bar's or baz's private util library
           (modules-write-file root "leak.ctm"
                               "import(\"util:helper\")
main: () -> Int = () => 0")
           (is (eq :module-not-found
                   (modules-diagnostic-code
                    (castam:check-project root :module "leak"))))
           ;; Caller alias does not match bar's own manifest name
           (modules-write-file root "vendor/bar/bad_self.ctm"
                               "import(\"bar:inner\")
x: Int = 0
export { x }")
           (modules-write-file root "call_bad_self.ctm"
                               "import(\"bar:bad_self\")
main: () -> Int = () => 0")
           (is (eq :module-not-found
                   (modules-diagnostic-code
                    (castam:check-project root :module "call_bad_self")))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test modules-bare-local-does-not-fall-through-to-libs
  (let* ((root (modules-temp-directory))
         (global-dir (modules-temp-directory))
         (old-env (uiop:getenv "CASTAM_LIB")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "CASTAM_LIB") (namestring global-dir))
           (modules-write-file root "project.ctm"
                               "export {
  name = \"app\",
  root = \".\",
  lib = [{ name = \"ext\", path = \"vendor/ext\" }],
  main = \"main.ctm\",
  entry = \"main\"
}")
           (modules-write-file root "vendor/ext/helper.ctm"
                               "x: Int = 1
export { x }")
           (modules-write-file global-dir "gext/ghelper.ctm"
                               "y: Int = 42
export { y }")
           (modules-write-file root "bad1.ctm"
                               "import(\"helper\")
main: () -> Int = () => 1")
           (is (eq :module-not-found
                   (modules-diagnostic-code
                    (castam:check-project root :module "bad1"))))
           (modules-write-file root "bad2.ctm"
                               "import(\"ghelper\")
main: () -> Int = () => 1")
           (is (eq :module-not-found
                   (modules-diagnostic-code
                    (castam:check-project root :module "bad2"))))
           (modules-write-file root "main.ctm"
                               "import(\"gext:ghelper\")
main: () -> Int = () => y
export { main }")
           (let* ((checked (castam:check-project root))
                  (ids (when (castam::checked-program-p checked)
                         (mapcar #'castam::core-definition-id
                                 (castam::checked-program-runtime-definitions checked))))
                  (value (castam:run-project root)))
             (is (castam::checked-program-p checked))
             (is (find "gext:ghelper:y" ids :test #'string=))
             (is (castam::rt-integer-p value))
             (is (= 42 (castam::rt-integer-value value)))))
      (if old-env
          (setf (uiop:getenv "CASTAM_LIB") old-env)
          (sb-posix:unsetenv "CASTAM_LIB"))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)
      (uiop:delete-directory-tree global-dir :validate t :if-does-not-exist :ignore))))

(test modules-export-toplevel-mutual-types-and-d-ctm
  (let ((root (modules-temp-directory)))
    (unwind-protect
         (progn
           (modules-write-file root "project.ctm"
                               "export { name = \"mutproj\", root = \".\", main = \"main.ctm\", entry = \"main\" }")
           (modules-write-file root "ast.ctm"
                               "mutual {
  Binder = { name: String, ty: CoreTerm }
  CoreTerm <- choice { Leaf(Int), Pi(List(Binder), CoreTerm) }
}
export { Binder, CoreTerm }")
           (modules-write-file root "main.ctm"
                               "ast = import(\"ast\")
evalTag: ast.CoreTerm -> Int
evalTag <- t => match (t) {
  @Leaf(n) => n,
  @Pi(_, body) => evalTag(body)
}
main: () -> Int = () => evalTag(Pi([{ name = \"x\", ty = Leaf(1) }], Leaf(9)))
export { main }")
           (let ((checked (castam:check-project root))
                 (value (castam:run-project root)))
             (is (castam::checked-program-p checked))
             (is (castam::rt-integer-p value))
             (is (= 9 (castam::rt-integer-value value))))
           ;; Valid type-only .d.ctm with mutual
           (modules-write-file root "types.d.ctm"
                               "mutual {
  Node = { children: List(Tree) }
  Tree <- choice { Leaf, Branch(Node) }
}
export { Node, Tree }")
           (is (castam::checked-program-p
                (castam:check-file (merge-pathnames "types.d.ctm" root))))
           ;; Runtime binding inside .d.ctm mutual rejected
           (modules-write-file root "bad_val.d.ctm"
                               "mutual { x: Int = 1 }")
           (is (eq :invalid-declaration
                   (modules-diagnostic-code
                    (castam:check-file (merge-pathnames "bad_val.d.ctm" root)))))
           ;; impl inside .d.ctm mutual rejected
           (modules-write-file root "bad_impl.d.ctm"
                               "mutual {
  T <- choice { Mk }
  impl Eq(T) = { eq = (a, b) => True }
}")
           (is (eq :invalid-declaration
                   (modules-diagnostic-code
                    (castam:check-file (merge-pathnames "bad_impl.d.ctm" root))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test modules-ffi-float-value-and-stdlib-root-discovery
  ;; Bug #7: parse-ffi-value handles float literals without crashing in parse-integer
  (let* ((tokens (castam:tokenize "1.5"))
         (parser (castam::make-parser :tokens tokens))
         (value (castam::parse-ffi-value parser)))
    (is (numberp value))
    (is (< (abs (- value 1.5d0)) 1d-6)))
  ;; Bug #9: stdlib root discovery resolves existing stdlib/ directory from nested dir
  (let ((root (modules-temp-directory)))
    (unwind-protect
         (progn
           (modules-write-file root "stdlib/prelude.ctm" "")
           (let* ((nested (merge-pathnames "impl/cl/dist/" root))
                  (found (castam::find-std-library-root-from-directory nested)))
             (ensure-directories-exist nested)
             (is (not (null found)))
             (is (probe-file (merge-pathnames "prelude.ctm" found)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
