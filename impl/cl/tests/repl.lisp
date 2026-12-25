(in-package #:castam-tests)

(in-suite castam-integration-tests)

(defun repl-temp-directory ()
  (let* ((root
           (merge-pathnames
            (format nil "castam-repl-~D-~D/"
                    (get-universal-time)
                    (random 1000000))
            #p"/tmp/"))
         (directory (merge-pathnames root #p"/")))
    (ensure-directories-exist directory)
    directory))

(defun repl-run-lines (lines &key project-root)
  (with-input-from-string (input (format nil "~{~A~%~}" lines))
    (let ((output (make-string-output-stream))
          (error-output (make-string-output-stream)))
      (let ((code (castam:run-repl
                   :input input
                   :output output
                   :error-output error-output
                   :prompt-p nil
                   :project-root project-root)))
        (values code
                (get-output-stream-string output)
                (get-output-stream-string error-output))))))

(defun repl-key (name)
  (case name
    (:up (format nil "~C[A" #\Escape))
    (:down (format nil "~C[B" #\Escape))
    (:right (format nil "~C[C" #\Escape))
    (:left (format nil "~C[D" #\Escape))
    (:delete (format nil "~C[3~~" #\Escape))
    (:home (format nil "~C[H" #\Escape))
    (:end (format nil "~C[F" #\Escape))
    (:shift-enter (format nil "~C[13;2u" #\Escape))
    (:alt-enter (concatenate 'string (string #\Escape) (string #\Return)))
    (otherwise (error "unknown key ~S" name))))

(test repl-block-comment-delimiters
  (is (castam::repl-delimiters-open-p "/* comment"))
  (is (castam::repl-delimiters-open-p "/** doc"))
  (is (not (castam::repl-delimiters-open-p "/* comment */")))
  (is (not (castam::repl-delimiters-open-p "/** doc */"))))

(test repl-help-and-command-aliases
  (multiple-value-bind (code output error-output)
      (repl-run-lines '(":help" ":q"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search ":help, :h" output))
    (is (search (format nil ":quit, :exit, :q      exit the REPL~%")
                output))
    (is (search (format nil "Shift+Enter / Ctrl-J  insert a new line without submitting~%")
                output)))
  (multiple-value-bind (code output error-output)
      (repl-run-lines '(":h" ":exit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search (format nil ":with-world <expr>    run expression with a fresh OSWorld(Ready)~%")
                output))))

(test repl-comment-record-and-os-display
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '("//"
         "//n8"
         "y = { x = 1 }"
         "y"
         "os"
         ":type os"
         ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (not (search "ok" output)))
    (is (search "{ x = 1 }: { x: Int }" output))
    (is (search (format nil "{~%  print = #<primitive>,") output))
    (is (search (format nil "}: OS~%OS~%") output)))
  (multiple-value-bind (code output error-output)
      (repl-run-lines '("y = {}" "y" ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "{}: Unit" output))))

(test repl-arrow-editing-and-history
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       (list (concatenate 'string
                          "x = 2"
                          (repl-key :left)
                          (repl-key :delete)
                          "3")
             "x"
             ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "defined x" output))
    (is (search "3: Int" output)))
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       (list "1"
             "2"
             (concatenate 'string
                          (repl-key :up)
                          (repl-key :up))
             (concatenate 'string
                          "3"
                          (repl-key :up)
                          (repl-key :down))
             ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "3: Int" output))))

(test repl-shift-enter-forces-newline-and-enter-confirms
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       (list "choose: (Bool) -> Int"
             (concatenate 'string
                          "choose <- (@True) => 1"
                          (repl-key :shift-enter)
                          "        <| (@False) => 2")
             "choose(False)"
             ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "defined choose" output))
    (is (search "2: Int" output)))
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       (list "choose: (Bool) -> Int"
             (concatenate 'string
                          "choose <- (@True) => 1"
                          (repl-key :alt-enter)
                          "        <| (@False) => 2")
             "choose(False)"
             ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "defined choose" output))
    (is (search "2: Int" output))))

(test repl-completed-multiline-submits-from-empty-trailing-line
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       (list "x ="
             (concatenate 'string
                          (repl-key :up)
                          (repl-key :right)
                          (repl-key :right)
                          (repl-key :right)
                          "1"
                          (repl-key :down))
             "x"
             ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "defined x" output))
    (is (search "1: Int" output))))

(test repl-multiline-line-navigation
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       (list "double: Int -> Int"
             (concatenate 'string
                          "double = x => x * 2"
                          (repl-key :up)
                          (string #\Backspace)
                          "t"
                          (repl-key :down))
             "double(21)"
             ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "defined double" output))
    (is (search "42: Int" output))))

(test repl-definitions-expressions-and-type
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '("x: Int = 40"
         "x + 2"
         ":type x + 2"
         "f: (Int, Int) -> Int = (a, b) => a + b"
         "f(20, 22)"
         "l: List(Int) = [1, 2]"
         "l"
         ":type l"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "defined x" output))
    (is (search "42: Int" output))
    (is (search "defined f" output))
    (is (search "[1, 2]: List(Int)" output))
    (is (search "List(Int)" output))))

(test repl-diagnostic-source-snippet
  (multiple-value-bind (code output error-output)
      (repl-run-lines '("#" ":quit"))
    (is (= 0 code))
    (is (equal "" output))
    (is (search (format nil
                        "lex/lex-error at 1:1: unexpected character '#'~% |~C#~% |~C^~%"
                        #\Tab #\Tab)
                error-output)))
  (multiple-value-bind (code output error-output)
      (repl-run-lines '("bad: Int = \"no\"" ":quit"))
    (is (= 0 code))
    (is (equal "" output))
    (is (search "elaborate/type-mismatch at 1:" error-output))
    (is (search (format nil " |~Cbad: Int = \"no\"~%" #\Tab) error-output))
    (is (search (format nil " |~C           ^~%" #\Tab) error-output))
    (is (search (format nil "  expected: Int~%  actual:   String~%")
                error-output))))

(test repl-diagnostic-expected-actual-display
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '("v: Vect(2, Int) = [1, 2]"
         "w: Vect(3, Int) = v"
         ":quit"))
    (is (= 0 code))
    (is (search "defined v" output))
    (is (search "elaborate/type-mismatch" error-output))
    (is (search (format nil
                        "  expected: Vect(3, Int)~%  actual:   Vect(2, Int)~%")
                error-output)))
  (let ((term (castam::make-core-meta :cell (castam::make-meta-cell :id 1))))
    (is (equal "?1"
               (castam::repl-format-doc-string
                (castam::repl-core-term-doc term))))))

(test repl-numeric-and-sequence-value-display
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '("S(S(S(Z)))"
         "2 as Fin(3)"
         "0 as Fin(3)"
         "[1, 2, 3]"
         "v: Vect(3, Int) = [10, 20, 30]"
         "v"
         ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "3: Nat" output))
    (is (search "2: Fin(3)" output))
    (is (search "0: Fin(3)" output))
    (is (search "[1, 2, 3]: List(Int)" output))
    (is (search "[10, 20, 30]: Vect(3, Int)" output))))

(test repl-typed-hole-goals-and-context
  (multiple-value-bind (code output error-output)
      (repl-run-lines '("x = map([1, 2, 3], ?)" ":quit"))
    (is (= 0 code))
    (is (not (search "defined x" output)))
    (is (search "elaborate/typed-hole" error-output))
    (is (search "expected: Int -> ?1" error-output))
    (is (not (search "expected: ? -> ?" error-output))))
  (multiple-value-bind (code output error-output)
      (repl-run-lines '("x: List(Int) = map([1, 2, 3], ?)" ":quit"))
    (is (= 0 code))
    (is (search "elaborate/typed-hole" error-output))
    (is (search "expected: Int -> Int" error-output)))
  (multiple-value-bind (code output error-output)
      (repl-run-lines '("f: (Int) -> Int = x => ?" ":quit"))
    (is (= 0 code))
    (is (search "elaborate/typed-hole" error-output))
    (is (search (format nil "  context:~%    x: Int~%") error-output)))
  (multiple-value-bind (code output error-output)
      (repl-run-lines '("f: Int -> Int = x => ?todo" ":quit"))
    (is (= 0 code))
    (is (search "typed hole ?todo cannot be completed" error-output))
    (is (search (format nil "  context:~%    x: Int~%") error-output)))
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '("map(?, (x: Int) => if x == 0 then False else True)"
         ":quit"))
    (is (= 0 code))
    (is (search "expected: ?1(Int)" error-output)))
  (multiple-value-bind (code output error-output)
      (repl-run-lines '("x = map(?foo, ?bar)" ":quit"))
    (is (= 0 code))
    (is (search "typed hole ?foo" error-output))
    (is (search "expected: ?1(?2)" error-output))
    (is (search (format nil "  constraints:~%    Functor(?1)~%")
                error-output))
    (is (search (format nil "    ?1: (A: erase Type) -> Type~%")
                error-output))
    (is (search "typed hole ?bar" error-output))
    (is (search "expected: ?2 -> ?3" error-output))
    (is (search (format nil "  metas:~%    ?2: Type~%    ?3: Type~%")
                error-output))))

(test repl-function-and-universe-type-display
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '("g = () => 1"
         "g"
         ":type g"
         "Type"
         ":type Type"
         "TypeUniverse(0)"
         "TypeUniverse(1)"
         ":type TypeUniverse"
         "id: <A: Type>(A) -> A = <A>(x) => x"
         ":type id"
         ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "#<function>: () -> Int" output))
    (is (search "(type-level) TypeUniverse(1)" output))
    (is (search "(type-level) TypeUniverse(2)" output))
    (is (search "(i: erase Nat) -> TypeUniverse(S(i))" output))
    (is (search "<A: Type>(A) -> A" output))))

(test repl-character-literals
  (multiple-value-bind (code output error-output)
      (repl-run-lines '("c = 'a'"
                        "c"
                        ":type c"
                        "show(c)"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "defined c" output))
    (is (search "'a': Char" output))
    (is (search "\"'a'\": String" output))))

(test repl-rollback-multiline-and-reset
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '("bad: Int = \"no\""
         "bad"
         "double: Int -> Int"
         "double = x => x * 2"
         "double(21)"
         ":paste"
         "triple: Int -> Int"
         "triple = x =>"
         "  x * 3"
         "."
         "triple(7)"
         ":reset"
         "double"
         ":quit"
         "this line must not run"))
    (is (= 0 code))
    (is (search "elaborate/type-mismatch" error-output))
    (is (search "elaborate/unknown-name" error-output))
    (is (not (search "defined bad" output)))
    (is (search "defined double" output))
    (is (search "42: Int" output))
    (is (search "defined triple" output))
    (is (search "21: Int" output))
    (is (search "reset" output))))

(test repl-load-reload-and-run
  (let* ((root (repl-temp-directory))
         (library (merge-pathnames "lib.ctm" root))
         (main (merge-pathnames "main.ctm" root)))
    (unwind-protect
         (progn
           (with-open-file (stream library
                                   :direction :output
                                   :if-exists :supersede
                                   :external-format :utf-8)
             (write-string "v: Int = 7" stream))
           (multiple-value-bind (code output error-output)
               (repl-run-lines
                '(":load lib.ctm"
                  "v"
                  ":reload"
                  "v"
                  ":reset"
                  "v")
                :project-root root)
             (is (= 0 code))
             (is (search "loaded lib.ctm" output))
             (is (search "reloaded" output))
             (is (search "7: Int" output))
             (is (search "elaborate/unknown-name" error-output)))
           (with-open-file (stream main
                                   :direction :output
                                   :if-exists :supersede
                                   :external-format :utf-8)
             (write-string "main: () -> Int = () => 99" stream))
           (multiple-value-bind (code output error-output)
               (repl-run-lines '(":run") :project-root root)
             (is (= 0 code))
             (is (equal "" error-output))
             (is (search "99: Int" output)))
           (multiple-value-bind (code output error-output)
               (repl-run-lines
                '("main: () -> Int = () => 5"
                  ":run")
                :project-root root)
             (is (= 0 code))
             (is (equal "" error-output))
             (is (search "5" output))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test repl-cli-entry
  (with-input-from-string (input (format nil "x: Int = 5~%x + 1~%:quit~%"))
    (let ((*standard-input* input)
          (output (make-string-output-stream))
          (error-output (make-string-output-stream)))
      (is (= 0 (castam:run-cli (list "repl")
                               :output output
                               :error-output error-output)))
      (is (search "6: Int" (get-output-stream-string output)))
      (is (equal "" (get-output-stream-string error-output)))))
  (multiple-value-bind (code output)
      (cli-run-command (list "--help"))
    (is (= 0 code))
    (is (search "castam repl" output))))

(test repl-imports-and-project-modules
  (let* ((root (repl-temp-directory)))
    (unwind-protect
         (progn
           (with-open-file (stream (merge-pathnames "util.ctm" root)
                                   :direction :output
                                   :if-exists :supersede
                                   :external-format :utf-8)
             (write-string "inc: Int -> Int = x => x + 1
export { inc }" stream))
           (multiple-value-bind (code output error-output)
               (repl-run-lines
                '("import(\"util\")"
                  "inc(41)"
                  "main: () -> Int = () => inc(41)"
                  ":run")
                :project-root root)
             (is (= 0 code))
             (is (equal "" error-output))
             (is (search "ok" output))
             (is (search "42: Int" output))
             (is (search "42" output)))
           (multiple-value-bind (code output error-output)
               (repl-run-lines
                '("import(\"std:format\")"
                  "showIntHex(255)")
                :project-root root)
             (is (= 0 code))
             (is (equal "" error-output))
             (is (search "\"ff\": String" output)))
           (multiple-value-bind (code output error-output)
               (repl-run-lines
                '("import(\"missing\")")
                :project-root root)
             (declare (ignore output))
             (is (= 0 code))
             (is (search "module/module-not-found" error-output))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test repl-with-world-type-and-annotation
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '(":with-world (w: affine OSWorld(Ready)) => let @{ io } = os.start(w) in os.randomInt(1, 100, io)"
         ":with-world w => let @{ io } = os.start(w) in os.randomInt(1, 100, io)"
         ":with-world (w: affine OSWorld(Ready)) => let @{ io } = os.start(w) in os.randomInt(1, 100, io).io"
         ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "}: { result: Int, io: affine IO }" output))
    (is (search "#<io>: affine IO" output))
    (is (= 2 (castam-tests::analysis-count-message
              "}: { result: Int, io: affine IO }" output)))))

(test repl-with-world-direct-argument-inference
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '(":with-world w => let @{ io } = os.start(w) in os.randomInt(1, 100, io).io"
         ":with-world `7`"
         ":quit"))
    (is (= 0 code))
    (is (equal "" error-output))
    (is (search "#<io>: affine IO" output))
    (is (search "7: Int" output))))

(test repl-with-world-command
  (multiple-value-bind (code output error-output)
      (repl-run-lines
       '(":paste"
         "runHello: affine OSWorld(Ready) -> Int = (w0) =>"
         "  let r = os.start(w0) in"
         "  let @{ io1 = io } = os.print(\"hello\\n\", r.io) in"
         "  42"
         ""
         "main: affine OSWorld(Ready) -> affine OSWorld(Done)"
         "main = (w0) =>"
         "  let r = os.start(w0) in"
         "  let @{ io1 = io } = os.print(\"done\\n\", r.io) in"
         "  os.exit(r.world, io1)"
         "."
         ":with-world runHello"
         ":with-world runHello"
         ":with-world main"
         ":with-world 1"
         ":with-world (w: affine OSWorld(Ready)) => 7"))
    (is (= 0 code))
    (is (search "hello" output))
    (is (search "42" output))
    (is (search "done" output))
    (is (search "exited with code 0" output))
    (is (search "7" output))
    (is (search "repl/with-world-entry-type" error-output))))

(test repl-session-caches-program-and-erased-definitions
  (let ((root (repl-temp-directory)))
    (unwind-protect
         (let* ((file (merge-pathnames "defs.ctm" root))
                (out (make-string-output-stream))
                (err (make-string-output-stream))
                (session (castam::make-repl-session
                          :module-name "repl"
                          :project-root root
                          :output out
                          :error-output err
                          :counter 0)))
           (with-open-file (stream file
                                   :direction :output
                                   :if-exists :supersede
                                   :external-format :utf-8)
             (write-string "addOne: Int -> Int = x => x + 1" stream))
           (castam::repl-load-file session (namestring file))
           (let ((program-after-load (castam::repl-session-cached-program session)))
             (is (not (null program-after-load)))
             (is (null (castam::repl-session-cached-erased-definitions session)))
             (castam::repl-execute-pending session "addOne(41)")
             (let ((cache-after-eval
                     (castam::repl-session-cached-erased-definitions session)))
               (is (eq program-after-load
                       (castam::repl-session-cached-program session)))
               (is (not (null cache-after-eval)))
               (is (plusp (hash-table-count cache-after-eval)))
               (castam::repl-execute-pending session "addOne(10)")
               (is (eq program-after-load
                       (castam::repl-session-cached-program session)))
               (is (eq cache-after-eval
                       (castam::repl-session-cached-erased-definitions session)))
               ;; Failed definition rolls back entries without dropping cache
               (castam::repl-execute-pending session "bad: Int = \"oops\"")
               (is (eq program-after-load
                       (castam::repl-session-cached-program session)))
               (is (eq cache-after-eval
                       (castam::repl-session-cached-erased-definitions session)))
               ;; Reload invalidates erased cache and picks up new file content
               (with-open-file (stream file
                                       :direction :output
                                       :if-exists :supersede
                                       :external-format :utf-8)
                 (write-string "addOne: Int -> Int = x => x + 100" stream))
               (castam::repl-reload-files session)
               (is (not (eq program-after-load
                            (castam::repl-session-cached-program session))))
               (is (null (castam::repl-session-cached-erased-definitions session)))
               (castam::repl-execute-pending session "addOne(1)")))
           (castam::repl-handle-command session ":reset" "")
           (is (null (castam::repl-session-cached-program session)))
           (is (null (castam::repl-session-cached-erased-definitions session)))
           (let ((output (get-output-stream-string out)))
             (is (search "42" output))
             (is (search "11" output))
             (is (search "101" output))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test repl-editor-wide-char-cursor-column
  (is (= 1 (castam::repl-char-display-width #\a)))
  (is (= 2 (castam::repl-char-display-width #\中)))
  (is (= 2 (castam::repl-char-display-width #\文)))
  (is (= 2 (castam::repl-char-display-width (code-char #xFF01))))
  (is (= 0 (castam::repl-char-display-width (code-char #x0301))))
  (is (= 8 (castam::repl-string-display-width "a中文b！")))
  (let* ((out (make-string-output-stream))
         (editor (castam::make-repl-editor
                  :lines (list "a中文b")
                  :row 0
                  :col 3)))
    (castam::repl-editor-render editor out t t)
    ;; "castam> " (8) + "a" (1) + "中" (2) + "文" (2) = 13
    (let ((rendered (get-output-stream-string out)))
      (is (search (format nil "~C[13C" (code-char 27)) rendered))))
  (let* ((out (make-string-output-stream))
         (editor (castam::make-repl-editor
                  :lines (list "中文")
                  :row 0
                  :col 1)))
    (castam::repl-editor-render editor out t t)
    ;; "castam> " (8) + "中" (2) = 10
    (let ((rendered (get-output-stream-string out)))
      (is (search (format nil "~C[10C" (code-char 27)) rendered)))))
