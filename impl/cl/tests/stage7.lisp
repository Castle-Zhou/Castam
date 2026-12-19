(in-package #:castam-tests)

(defun stage7-temp-directory ()
  (let* ((root
           (merge-pathnames
            (format nil "castam-stage7-~D-~D/"
                    (get-universal-time)
                    (random 1000000))
            #p"/tmp/"))
         (directory (merge-pathnames root #p"/")))
    (ensure-directories-exist directory)
    directory))

(defun stage7-write-module (root module-name source)
  (let ((path (merge-pathnames (format nil "~A.ctm" module-name) root)))
    (ensure-directories-exist path)
    (with-open-file (output path
                            :direction :output
                            :if-exists :supersede
                            :external-format :utf-8)
      (write-string source output))
    path))

(defun stage7-diagnostic-code (result)
  (if (castam::diagnostic-p result)
      (castam::diagnostic-code result)
      :ok))

(defun stage7-make-project (&rest files)
  (let ((root (stage7-temp-directory)))
    (loop for (name source) on files by #'cddr
          do (stage7-write-module root name source))
    root))

(test stage7-module-import-binding-and-bare-import
  (let* ((root
           (stage7-make-project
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

(test stage7-module-exported-type-and-constructor
  (let* ((root
           (stage7-make-project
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

(test stage7-module-privacy
  (let* ((root
           (stage7-make-project
            "util"
            "double: Int -> Int = x => x * 2
secret: Int -> Int = x => x + 1
export { double }"
            "main"
            "util = import(\"util\")
main: () -> Int = () => util.secret(1)"))
         (result (castam:check-project root :module "main")))
    (is (eq :missing-field (stage7-diagnostic-code result)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test stage7-module-diamond-graph-and-cache
  (let* ((root
           (stage7-make-project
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

(test stage7-module-errors
  (let* ((cycle-root
           (stage7-make-project
            "a" "b = import(\"b\")
x: Int = 1"
            "b" "a = import(\"a\")
x: Int = 1"))
         (cycle (castam:check-project cycle-root :module "a")))
    (is (eq :module-cycle (stage7-diagnostic-code cycle)))
    (uiop:delete-directory-tree cycle-root :validate t :if-does-not-exist :ignore))
  (let* ((path-root
           (stage7-make-project
            "main" "x = import(\"../evil\")
main: () -> Int = () => 1"))
         (result (castam:check-project path-root :module "main")))
    (is (eq :invalid-module-path (stage7-diagnostic-code result)))
    (uiop:delete-directory-tree path-root :validate t :if-does-not-exist :ignore))
  (let* ((missing-root
           (stage7-make-project
            "main" "x = import(\"missing\")
main: () -> Int = () => 1"))
         (result (castam:check-project missing-root :module "main")))
    (is (eq :module-not-found (stage7-diagnostic-code result)))
    (uiop:delete-directory-tree missing-root :validate t :if-does-not-exist :ignore))
  (let* ((declaration-only-root
           (stage7-make-project
            "main" "x = import(\"dev\")
main: () -> Int = () => 1"))
         (dpath (merge-pathnames "dev.d.ctm" declaration-only-root)))
    (with-open-file (output dpath :direction :output :if-exists :supersede)
      (write-string "oracle Device: Type" output))
    (let ((result (castam:check-project declaration-only-root :module "main")))
      (is (eq :missing-module-implementation
              (stage7-diagnostic-code result))))
    (uiop:delete-directory-tree declaration-only-root :validate t :if-does-not-exist :ignore))
  (let* ((reserved-root
           (stage7-make-project
            "main" "x = import(\"foo.d\")
main: () -> Int = () => 1"))
         (result (castam:check-project reserved-root :module "main")))
    (is (eq :reserved-module-name (stage7-diagnostic-code result)))
    (uiop:delete-directory-tree reserved-root :validate t :if-does-not-exist :ignore)))

(test stage7-module-export-entry
  (let* ((root
           (stage7-make-project
            "main"
            "main: () -> Int = () => 7
export main"))
         (value (castam:run-project root :module "main" :entry "main")))
    (is (castam::rt-integer-p value))
    (is (= 7 (castam::rt-integer-value value)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))

(test stage7-parser-bare-import-item
  (let ((program (parse-program-raw "import(\"util\")
main: () -> Int = () => 1")))
    (is (castam::surface-import-p
         (first (castam::surface-program-items program))))))
