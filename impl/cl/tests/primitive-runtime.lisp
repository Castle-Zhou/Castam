(in-package #:castam-tests)

(defun primitive-runtime-source-pathname ()
  (asdf:system-relative-pathname :castam "src/runtime/primitive-runtime.lisp"))

(defun run-primitive-runtime-standalone (body-forms)
  (let* ((forms (append (list (list 'load
                                    (namestring (primitive-runtime-source-pathname))))
                        body-forms
                        (list '(sb-ext:exit :code 0))))
         (args (append (list "--noinform" "--non-interactive")
                       (mapcan (lambda (form) (list "--eval" (write-to-string form)))
                               forms)))
         (process (sb-ext:run-program (car sb-ext:*posix-argv*) args
                                      :search t :wait t
                                      :output nil :error nil)))
    (sb-ext:process-exit-code process)))

(test primitive-runtime-skeleton-contract
  (is (eq (pr:call-with-float-traps-masked (lambda () 42)) 42))
  (is (= (pr:wrap-fixed-integer 255 8 t) -1))
  (is (= (pr:wrap-fixed-integer 255 8 nil) 255))
  (is (= (pr:int-to-nat-count -5) 0))
  (is (= (pr:int-to-nat-count 5) 5))
  (is (pr:positive-int-p 1))
  (is (not (pr:positive-int-p 0))))

(test primitive-runtime-loads-without-compiler
  (is (= 0
         (run-primitive-runtime-standalone
          '((unless (and (= (pr:wrap-fixed-integer 128 8 t) -128)
                         (= (pr:int-to-nat-count -1) 0))
              (sb-ext:exit :code 1)))))))

(defparameter +pr-test-float-params+
  (list :display-nan "NaN"
        :display-pos-inf "Infinity"
        :display-neg-inf "-Infinity"
        :fixed-format-control "~F"
        :non-finite-round-error :invalid-argument))

(defparameter +pr-test-string-params+
  (list :line-separator-code 10
        :whitespace-char-codes (list 32 9 10 13)))

(defparameter +pr-test-seed-params+
  (list :mask #xFFFFFFFFFFFFFFFF
        :gamma #x9E3779B97F4A7C15
        :mult1 #xBF58476D1CE4E5B9
        :mult2 #x94D049BB133111EB
        :shift1 30
        :shift2 27
        :shift3 31))

(test primitive-runtime-numeric-and-float
  (multiple-value-bind (v ok) (pr:parse-int "-42")
    (is (eq t ok))
    (is (= v -42)))
  (multiple-value-bind (v ok) (pr:parse-int "+8")
    (is (eq t ok))
    (is (= v 8)))
  (dolist (bad '("" "-" "+" " 1" "12a" "0x10"))
    (multiple-value-bind (v ok) (pr:parse-int bad)
      (declare (ignore v))
      (is (not ok))))
  (multiple-value-bind (v ok) (pr:parse-float "5e-324")
    (is (eq t ok))
    (is (and (> v 0.0d0) (< v 1.0d-320))))
  (multiple-value-bind (v ok) (pr:parse-float "-0")
    (is (eq t ok))
    (is (minusp (float-sign v))))
  (dolist (bad '("" "." "#x10" "1d3" "foo" " 1.0" "1.0 " "1e" "1e309"))
    (multiple-value-bind (v ok) (pr:parse-float bad)
      (declare (ignore v))
      (is (not ok))))
  (dolist (good '("0.5" "1." ".5" "+1.5e2" "-2.5e-1"))
    (multiple-value-bind (v ok) (pr:parse-float good)
      (declare (ignore v))
      (is (eq t ok))))
  (is (equal "1.2000" (pr:format-fixed-float 1.2d0 4 +pr-test-float-params+)))
  (is (equal "2" (pr:format-fixed-float 2.5d0 0 +pr-test-float-params+)))
  (is (equal "4" (pr:format-fixed-float 3.5d0 0 +pr-test-float-params+)))
  (is (equal "-0.00" (pr:format-fixed-float -0.0d0 2 +pr-test-float-params+)))
  (multiple-value-bind (v err) (pr:float-round 3.7d0 :floor +pr-test-float-params+)
    (is (null err))
    (is (= v 3)))
  (multiple-value-bind (v err) (pr:float-round 3.7d0 :ceil +pr-test-float-params+)
    (is (null err))
    (is (= v 4)))
  (multiple-value-bind (v err)
      (pr:float-round sb-ext:double-float-positive-infinity
                      :floor +pr-test-float-params+)
    (is (null v))
    (is (eq (getf err :code) :invalid-argument)))
  (multiple-value-bind (v err) (pr:numeric-op :div :integer '(7 0) nil)
    (is (null v))
    (is (eq (getf err :code) :division-by-zero))
    (is (equal (getf err :message) "integer division by zero")))
  (multiple-value-bind (v err) (pr:numeric-op :mod :integer '(7 0) nil)
    (is (null v))
    (is (equal (getf err :message) "integer modulo by zero")))
  (multiple-value-bind (v err) (pr:numeric-op :eq :float '(0.0d0 0.0d0) nil)
    (is (null err))
    (is (eq v t)))
  (is (= (pr:conversion-op :fixed-to-int 255 nil 8 t) -1))
  (is (= (pr:conversion-op :int-to-fixed 300 nil 8 nil) 44))
  (is (typep (pr:conversion-op :int-to-float 1 nil 32 nil) 'single-float)))

(test primitive-runtime-seed-golden
  (is (= (pr:seed-from-int -1 +pr-test-seed-params+) #xFFFFFFFFFFFFFFFF))
  (multiple-value-bind (s1 v1)
      (pr:seed-next (pr:seed-from-int 42 +pr-test-seed-params+) +pr-test-seed-params+)
    (is (= v1 13679457532755275413))
    (multiple-value-bind (s2 v2) (pr:seed-next s1 +pr-test-seed-params+)
      (declare (ignore s2))
      (is (= v2 2949826092126892291)))))

(test primitive-runtime-pure-golden-standalone
  (is (= 0
         (run-primitive-runtime-standalone
          `((let ((fp ',+pr-test-float-params+)
                  (sp ',+pr-test-seed-params+))
              (unless (equal (pr:format-fixed-float -0.0d0 2 fp) "-0.00")
                (sb-ext:exit :code 1))
              (unless (equal (pr:format-fixed-float 3.5d0 0 fp) "4")
                (sb-ext:exit :code 2))
              (multiple-value-bind (v ok) (pr:parse-float "5e-324")
                (unless (and ok (> v 0.0d0)) (sb-ext:exit :code 3)))
              (multiple-value-bind (s1 v1) (pr:seed-next (pr:seed-from-int 42 sp) sp)
                (declare (ignore s1))
                (unless (= v1 13679457532755275413)
                  (sb-ext:exit :code 4)))
              (multiple-value-bind (v err) (pr:numeric-op :div :integer '(1 0) nil)
                (declare (ignore v))
                (unless (eq (getf err :code) :division-by-zero)
                  (sb-ext:exit :code 5)))))))))

(test primitive-runtime-string-char-array
  (let ((sp +pr-test-string-params+))
    (is (= 3 (pr:str-length "aλ中")))
    (multiple-value-bind (c ok) (pr:str-char-at "aλ中" 2)
      (is (eq t ok))
      (is (char= c #\中)))
    (multiple-value-bind (c ok) (pr:str-char-at "a" 1)
      (is (null c))
      (is (not ok)))
    (is (equal '(#\a #\λ) (pr:str-to-chars "aλ")))
    (is (equal "aλ" (pr:str-from-chars (list #\a #\λ))))
    (is (equal "bc" (pr:str-substring 1 2 "abcde")))
    (is (equal "" (pr:str-substring 10 3 "abc")))
    (is (equal '("a" "b" "") (pr:str-lines (format nil "a~%b~%") sp)))
    (is (equal '("a" "b")
               (pr:str-words (format nil "  a~C ~C~%b  " #\Tab #\Return) sp)))
    (is (equal '("a" "" "b") (pr:str-split "a,,b" ",")))
    (is (equal '("a" "b") (pr:str-split "ab" "")))
    (is (equal "a,b" (pr:str-join "," (list "a" "b"))))
    (is (equal "a" (pr:str-trim (format nil " ~C~C~%a~% " #\Tab #\Return) sp)))
    (is (pr:str-starts-with "hello" "he"))
    (is (not (pr:str-starts-with "hi" "hello")))
    (is (pr:str-ends-with "hello" "lo"))
    (is (pr:str-contains "hello" "ll"))
    (is (equal "ABC" (pr:str-to-upper "abc")))
    (is (equal "abc" (pr:str-to-lower "ABC")))
    (is (pr:str-eq "x" "x"))
    (is (pr:str-lt "a" "b"))
    (is (equal "ab" (pr:str-concat "a" "b"))))
  (is (pr:chr-is-digit #\7))
  (is (pr:chr-is-alpha #\Z))
  (is (pr:chr-is-space #\Tab +pr-test-string-params+))
  (is (not (pr:chr-is-space (code-char 160) +pr-test-string-params+)))
  (is (char= (pr:chr-to-upper #\a) #\A))
  (is (char= (pr:chr-to-lower #\A) #\a))
  (is (= 65 (pr:chr-to-int #\A)))
  (multiple-value-bind (c ok) (pr:chr-from-int #xD800)
    (is (null c))
    (is (not ok)))
  (multiple-value-bind (c ok) (pr:chr-from-int #x1F600)
    (is (eq t ok))
    (is (char= c (code-char #x1F600))))
  (is (equal "x" (pr:chr-show #\x)))
  (is (pr:chr-eq #\a #\a))
  (is (pr:chr-lt #\a #\b))
  (let ((v (vector 'a 'b 'c)))
    (multiple-value-bind (e ok) (pr:vec-at v 1)
      (is (eq t ok))
      (is (eq e 'b)))
    (multiple-value-bind (nv ok) (pr:vec-modify v 0 'z)
      (is (eq t ok))
      (is (equalp nv #(z b c)))
      (is (equalp v #(a b c))))
    (multiple-value-bind (s ok) (pr:vec-slice 3 1 2 v)
      (is (eq t ok))
      (is (equalp s #(b c))))
    (multiple-value-bind (s ok) (pr:vec-slice 3 2 2 v)
      (is (null s))
      (is (not ok)))))

(test primitive-runtime-string-array-standalone
  (is (= 0
         (run-primitive-runtime-standalone
          `((let ((sp ',+pr-test-string-params+))
              (unless (equal (pr:str-lines (format nil "a~%") sp) '("a" ""))
                (sb-ext:exit :code 1))
              (unless (equal (pr:str-words " a  b " sp) '("a" "b"))
                (sb-ext:exit :code 2))
              (multiple-value-bind (c ok) (pr:chr-from-int #xD800)
                (declare (ignore c))
                (unless (not ok) (sb-ext:exit :code 3)))
              (multiple-value-bind (nv ok) (pr:vec-modify #(1 2 3) 1 9)
                (unless (and ok (equalp nv #(1 9 3))) (sb-ext:exit :code 4)))))))))
