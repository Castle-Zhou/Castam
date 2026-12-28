(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun analysis-diagnostic-codes (result)
  (mapcar #'castam:diagnostic-code
          (castam:analysis-result-diagnostics result)))

(defun analysis-count-message (string haystack)
  (let ((count 0)
        (position 0))
    (loop for index = (search string haystack :start2 position)
          while index
          do (incf count)
             (setf position (+ index (length string))))
    count))

(test analysis-result-and-semantic-info
  (let ((result (castam:analyze-source
                 "/** doc */
x: Int = 1
y: Int = x + 1"
                 :path "/tmp/demo.ctm")))
    (is (null (castam:analysis-result-diagnostics result)))
    (is (castam:analysis-result-checked-program result))
    (let* ((info (castam:analysis-result-semantic-info result))
           (definitions (castam::semantic-info-definitions info))
           (occurrences (castam::semantic-info-occurrences info))
           (x-definition
             (find "x" definitions
                   :key #'castam::semantic-definition-name
                   :test #'string=))
           (x-occurrence
             (find "x" occurrences
                   :key #'castam::semantic-occurrence-name
                   :test #'string=)))
      (is (not (null x-definition)))
      (is (equal "doc"
                 (castam::semantic-definition-documentation x-definition)))
      (is (equal "/tmp/demo.ctm"
                 (castam::semantic-definition-path x-definition)))
      (is (string= "main:x"
                   (castam::semantic-definition-id x-definition)))
      (is (not (null (castam::semantic-definition-signature x-definition))))
      (is (not (null x-occurrence)))
      (is (eq :global
              (castam::semantic-occurrence-target-kind x-occurrence)))
      (is (string= "main:x"
                   (castam::semantic-occurrence-target-id x-occurrence)))
      (is (not (null (castam::semantic-occurrence-type x-occurrence)))))))

(test analysis-multiple-diagnostics-and-poisoning
  (let ((result (castam:analyze-source
                 "a: Int = \"bad\"
b: Bool = 1")))
    (is (= 2 (length (castam:analysis-result-diagnostics result))))
    (is (= 2 (count :type-mismatch
                    (analysis-diagnostic-codes result))))
    (is (null (castam:analysis-result-checked-program result))))
  (let* ((source "x: Int = \"bad\"
y: Int = x + 1
z: Int = \"also bad\"")
         (result (castam:analyze-source source)))
    (is (= 2 (length (castam:analysis-result-diagnostics result))))
    (is (not (member :unknown-name
                     (analysis-diagnostic-codes result))))
    (is (castam:diagnostic-p (castam:check-source source)))))

(test analysis-lexer-and-parser-recovery
  (multiple-value-bind (tokens docs errors)
      (castam::tokenize-recovering "a # b")
    (declare (ignore docs))
    (is (= 1 (length errors)))
    (is (= 3 (length tokens))))
  (multiple-value-bind (tokens docs errors)
      (castam::tokenize-recovering
       (format nil "x = \"oops~%y = 1"))
    (declare (ignore docs))
    (is (= 1 (length errors)))
    (is (some (lambda (token)
                (and (eq (castam::token-kind token) :identifier)
                     (string= (castam::token-lexeme token) "y")))
              (coerce tokens 'list))))
  (let* ((result (castam:analyze-source "x = (
y: Int = 1"))
         (items (castam::surface-program-items
                 (castam:analysis-result-surface result))))
    (is (= 1 (length (castam:analysis-result-diagnostics result))))
    (is (eq :parse-error
            (first (analysis-diagnostic-codes result))))
    (is (some #'castam::surface-error-p items))
    (is (some (lambda (item)
                (and (castam::surface-binding-p item)
                     (string= "y" (castam::surface-binding-name item))))
              items)))
  (let ((result (castam:analyze-source "x = 1
/* unterminated")))
    (is (eq :lex-error (first (analysis-diagnostic-codes result))))))

(test analysis-module-diagnostics-and-overlay
  (let ((root (modules-temp-directory)))
    (unwind-protect
         (progn
           (modules-write-module
            root "util"
            "value: Int = \"bad\"
helper: Int = 1
export { value, helper }")
           (modules-write-module
            root "main"
            "import(\"util\")
broken: Int = \"bad main\"
ok: Int = 1")
           (let* ((result (castam:analyze-project root :module "main"))
                  (diagnostics
                    (castam:analysis-result-diagnostics result)))
             (is (= 2 (length diagnostics)))
             (is (some (lambda (diagnostic)
                         (search "util.ctm"
                                 (or (castam:diagnostic-path diagnostic)
                                     "")))
                       diagnostics))
             (is (some (lambda (diagnostic)
                         (search "main.ctm"
                                 (or (castam:diagnostic-path diagnostic)
                                     "")))
                       diagnostics)))
           (let ((store (castam::make-source-store)))
             (castam:source-store-put
              store (merge-pathnames "util.ctm" root)
              "value: Int = 1
helper: Int = 1
export { value, helper }")
             (let* ((result
                      (castam:analyze-project
                       root :module "main" :source-store store))
                    (diagnostics
                      (castam:analysis-result-diagnostics result)))
               (is (= 1 (length diagnostics)))
               (is (search "main.ctm"
                           (castam:diagnostic-path
                            (first diagnostics)))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (let ((project (modules-temp-directory)))
    (unwind-protect
         (progn
           (modules-write-module
            project "main"
            "import(\"fresh\")
main: () -> Int = () => freshValue")
           (let ((disk-result
                   (castam:analyze-project project :module "main"))
                 (store (castam::make-source-store)))
             (is (member :module-not-found
                         (analysis-diagnostic-codes disk-result)))
             (castam:source-store-put
              store (merge-pathnames "fresh.ctm" project)
              "freshValue: Int = 7
export { freshValue }")
             (let ((overlay-result
                     (castam:analyze-project
                      project :module "main" :source-store store)))
               (is (null (castam:analysis-result-diagnostics
                          overlay-result)))
               (is (castam:analysis-result-checked-program
                    overlay-result)))))
      (uiop:delete-directory-tree project :validate t
                                  :if-does-not-exist :ignore)))
  (let ((root (modules-temp-directory)))
    (unwind-protect
         (progn
           (modules-write-module
            root "dep"
            "depValue: Int = \"bad\"
export { depValue }")
           (modules-write-module
            root "app"
            "import(\"dep\")
useValue: Int = depValue")
           (let* ((result (castam:analyze-project root :module "app"))
                  (diagnostics
                    (castam:analysis-result-diagnostics result)))
             (is (= 1 (length diagnostics)))
             (is (search "dep.ctm"
                         (castam:diagnostic-path
                          (first diagnostics))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test analysis-lsp-position-conversion
  (let ((source (format nil "~A~%~A" "😀a" "β"))
        (crlf-source (format nil "ab~C~%cd" #\Return)))
    (multiple-value-bind (line character)
        (castam::source-position->lsp source 1 3)
      (is (= 0 line))
      (is (= 3 character)))
    (multiple-value-bind (line character)
        (castam::source-position->lsp source 2 1)
      (is (= 1 line))
      (is (= 0 character)))
    (multiple-value-bind (line character)
        (castam::source-position->lsp crlf-source 2 2)
      (is (= 1 line))
      (is (= 1 character)))
    (multiple-value-bind (start-line start-character end-line end-character)
        (castam::span->lsp-range
         source
         (castam::make-span :start-line 1 :start-column 3
                            :end-line 2 :end-column 2))
      (is (= 0 start-line))
      (is (= 3 start-character))
      (is (= 1 end-line))
      (is (= 1 end-character)))
    ;; Edge cases for cached source-line-start-index and utf16-substring-width
    (is (= 0 (castam::source-line-start-index "" 1)))
    (is (null (castam::source-line-start-index "" 2)))
    (is (null (castam::source-line-start-index source 0)))
    (is (null (castam::source-line-start-index (format nil "a~%") 2)))
    (is (= 4 (castam::source-line-start-index crlf-source 2)))
    (is (null (castam::source-line-start-index crlf-source 3)))
    (let ((cr-source (format nil "a~Cb" #\Return)))
      (is (= 2 (castam::source-line-start-index cr-source 2))))
    (is (= 3 (castam::utf16-substring-width "😀a" 0 2)))))

(test analysis-prelude-cache-and-isolation
  (let ((castam::*prelude-snapshot-cache* nil)
        (castam::*prelude-parse-count* 0))
    (let ((first (castam:analyze-source "x: Int = 1"))
          (second (castam:analyze-source "y: Bool = True")))
      (is (= 1 castam::*prelude-parse-count*))
      (is (null (castam:analysis-result-diagnostics first)))
      (is (null (castam:analysis-result-diagnostics second)))
      (is (= 1 (length (castam::semantic-info-definitions
                        (castam:analysis-result-semantic-info first)))))
      (is (= 1 (length (castam::semantic-info-definitions
                        (castam:analysis-result-semantic-info second)))))
      (is (< (length (castam::semantic-info-occurrences
                      (castam:analysis-result-semantic-info first)))
             10)))))

(test analysis-implicit-heading-eof-and-repl-continuation
  (let ((source "mulMatrix = <n: erase Nat, m: erase Nat, k: erase Nat, A: Type>(a: Matrix(n, m, A), b: Matrix(m, k, A)) =>"))
    (handler-case (parse-program-raw source)
      (castam::parser-error (condition)
        (is (eq :eof
                (castam::token-kind
                 (castam::parser-error-token condition))))
        (is (search "expected an expression"
                    (castam::parser-error-message condition)))
        (is (castam::repl-source-incomplete-p source)))))
  (is (castam::surface-program-p
       (parse-program-raw "f = <A: Type>(x: A) => x")))
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '("f = <A: Type>(x: A) =>"
         "  x"
         ":type f"
         ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "defined f" output))
    (is (search "<A: Type>(x: A) -> A" output))))

(test analysis-cli-and-repl-multiple-diagnostics
  (let ((root (cli-temp-directory)))
    (unwind-protect
         (let ((main (cli-write-file
                      root "main.ctm"
                      "a: Int = \"bad\"
b: Bool = 1")))
           (declare (ignore main))
           (multiple-value-bind (code output error-output)
               (cli-run-command (list "check" (namestring root)))
             (is (= 1 code))
             (is (equal "" output))
             (is (= 2 (analysis-count-message
                        "type-mismatch" error-output))))
           (multiple-value-bind (code output error-output)
               (repl-run-lines
                (list (format nil ":load ~A"
                              (namestring
                               (merge-pathnames "main.ctm" root)))
                      ":quit"))
             (declare (ignore output))
             (is (= 0 code))
             (is (= 2 (analysis-count-message
                        "type-mismatch" error-output)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test analysis-preserves-interface-with-typed-hole-and-family-ctor-span
  ;; Bug #10: analyze-source preserves module interface when only :typed-hole diagnostics exist
  (let* ((source "ok: Int = 1
wip: Int -> Int = x => ?
export { ok }")
         (result (castam:analyze-source source :module-name "main"))
         (diags (castam:analysis-result-diagnostics result)))
    (is (= 1 (length diags)))
    (is (eq :typed-hole (castam:diagnostic-code (first diags))))
    (is (null (castam:analysis-result-checked-program result)))
    (is (not (null (castam:analysis-result-interface result)))))
  ;; Bug #12: family constructor pattern occurrence uses constructor pattern span, not match span
  (let* ((source "headOrZero: <n: erase Nat>(Vect(n, Int)) -> Int
headOrZero = <n: erase Nat>(v) =>
  match (v) {
    @Nil => 0,
    @Cons(x, _) => x
  }")
         (result (castam:analyze-source source :module-name "main"))
         (occurrences (castam::semantic-info-occurrences
                       (castam:analysis-result-semantic-info result)))
         (nil-occ (find "Nil" occurrences
                        :key #'castam::semantic-occurrence-name
                        :test #'string=))
         (cons-occ (find "Cons" occurrences
                         :key #'castam::semantic-occurrence-name
                         :test #'string=)))
    (is (null (castam:analysis-result-diagnostics result)))
    (is (not (null nil-occ)))
    (is (not (null cons-occ)))
    (when nil-occ
      (is (= 4 (castam::span-start-line
                (castam::semantic-occurrence-span nil-occ)))))
    (when cons-occ
      (is (= 5 (castam::span-start-line
                (castam::semantic-occurrence-span cons-occ)))))))

(test analysis-signed-typed-hole-does-not-poison-downstream
  ;; Separate signature + hole body does not poison downstream definitions
  (let* ((source "f: Int -> Int
f = x => ?
g: Int -> Int
g = x => f(x) + 1")
         (result (castam:analyze-source source :module-name "main"))
         (diags (castam:analysis-result-diagnostics result)))
    (is (= 1 (length diags)))
    (is (eq :typed-hole (castam:diagnostic-code (first diags))))
    (is (some (lambda (occ)
                (and (string= "f" (castam::semantic-occurrence-name occ))
                     (= 4 (castam::span-start-line
                           (castam::semantic-occurrence-span occ)))))
              (castam::semantic-info-occurrences
               (castam:analysis-result-semantic-info result)))))
  ;; Downstream real type error against signed hole-containing definition is still caught
  (let* ((source "f: Int -> Int = x => ?
g: Int -> Int = x => f(\"bad\")")
         (result (castam:analyze-source source :module-name "main"))
         (codes (mapcar #'castam:diagnostic-code
                        (castam:analysis-result-diagnostics result))))
    (is (member :typed-hole codes))
    (is (member :type-mismatch codes)))
  ;; Mutual block with signed hole-containing member does not poison downstream callers
  (let* ((source "mutual {
  f: Int -> Int
  f = x => ?
  g: Int -> Int
  g = x => f(x) + 1
}
h: Int -> Int = x => f(\"wrong\")")
         (result (castam:analyze-source source :module-name "main"))
         (codes (mapcar #'castam:diagnostic-code
                        (castam:analysis-result-diagnostics result))))
    (is (member :typed-hole codes))
    (is (member :type-mismatch codes)))
  ;; CLI check-source still rejects programs with typed holes
  (let ((checked (castam:check-source "f: Int -> Int = x => ?
g: Int -> Int = x => f(x) + 1")))
    (is (castam::diagnostic-p checked))
    (when (castam::diagnostic-p checked)
      (is (eq :typed-hole (castam:diagnostic-code checked))))))
