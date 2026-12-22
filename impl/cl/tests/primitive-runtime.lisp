(in-package #:castam-tests)

(defun primitive-runtime-source-pathname ()
  (asdf:system-relative-pathname :castam "src/runtime/primitive-runtime.lisp"))

(defun run-primitive-runtime-standalone (body-forms)
  (let* ((path-form (write-to-string
                     (namestring (primitive-runtime-source-pathname))))
         (script (append (list (format nil "(load ~A)" path-form))
                         body-forms
                         (list "(sb-ext:exit :code 0)")))
         (args (append (list "--noinform" "--non-interactive")
                       (mapcan (lambda (form) (list "--eval" form)) script)))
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
          '("(unless (and (= (pr:wrap-fixed-integer 128 8 t) -128)
                          (= (pr:int-to-nat-count -1) 0))
                (sb-ext:exit :code 1))")))))
