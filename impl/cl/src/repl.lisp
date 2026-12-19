(in-package #:castam)

(defstruct repl-entry
  kind
  path
  source)

(defstruct repl-session
  module-name
  entries
  project-root
  output
  error-output
  counter)

(defparameter *repl-format-module-name* "main")

(defun repl-trim (string)
  (string-trim '(#\Space #\Tab #\Return #\Newline) string))

(defun repl-write-line (stream format-control &rest arguments)
  (apply #'format stream format-control arguments)
  (terpri stream)
  (finish-output stream))

(defun repl-condition->diagnostic (condition)
  (cond
    ((typep condition 'lexer-error) (lexer-error->diagnostic condition))
    ((typep condition 'parser-error) (parser-error->diagnostic condition))
    ((typep condition 'castam-elaboration-error)
     (castam-elaboration-error-diagnostic condition))
    ((typep condition 'core-type-error)
     (core-type-error->diagnostic condition))
    ((typep condition 'core-definition-error)
     (core-definition-error->diagnostic condition))
    ((typep condition 'core-eval-error)
     (core-eval-error->diagnostic condition))
    ((typep condition 'core-syntax-error)
     (core-syntax-error->diagnostic condition))
    ((typep condition 'erasure-error)
     (erasure-error->diagnostic condition))
    ((typep condition 'runtime-error)
     (runtime-error->diagnostic condition))
    (t
     (make-diagnostic
      :phase :repl
      :code :repl-error
      :message (format nil "~A" condition)))))

(defun repl-print-diagnostic (diagnostic stream)
  (let ((span (diagnostic-span diagnostic)))
    (if span
        (repl-write-line stream
                         "~(~A~)/~(~A~) at ~D:~D: ~A"
                         (diagnostic-phase diagnostic)
                         (diagnostic-code diagnostic)
                         (span-start-line span)
                         (span-start-column span)
                         (diagnostic-message diagnostic))
        (repl-write-line stream
                         "~(~A~)/~(~A~): ~A"
                         (diagnostic-phase diagnostic)
                         (diagnostic-code diagnostic)
                         (diagnostic-message diagnostic)))))

(defun repl-shorten-global-id (id)
  (let ((module-prefix (format nil "~A:" *repl-format-module-name*)))
    (cond
      ((string= id "std:Type") "Type")
      ((and (>= (length id) 4)
            (string= "std:" id :end2 4))
       (subseq id 4))
      ((and (>= (length id) (length module-prefix))
            (string= module-prefix id
                     :end2 (length module-prefix)))
       (subseq id (length module-prefix)))
      (t id))))

(defun repl-multiplicity-prefix (multiplicity)
  (case multiplicity
    (:affine "affine ")
    (:linear "linear ")
    (:erased "erase ")
    (otherwise "")))

(defun repl-format-annotated-type (term multiplicity)
  (concatenate 'string
               (repl-multiplicity-prefix multiplicity)
               (repl-format-core-term term)))

(defun repl-format-binder (binder)
  (let* ((name (core-binder-name binder))
         (type (core-binder-type binder))
         (multiplicity (core-effective-binder-multiplicity binder))
         (anonymous-p (or (null name)
                          (zerop (length name))
                          (char= (char name 0) #\$))))
    (if anonymous-p
        (repl-format-annotated-type type multiplicity)
        (format nil "~A: ~A" name
                (repl-format-annotated-type type multiplicity)))))

(defun repl-format-pi-group (term)
  (let* ((binders (remove-if
                   (lambda (binder)
                     (member (core-binder-role binder)
                             '(:dictionary :proof)))
                   (core-pi-group-binders term)))
         (implicit
           (remove-if-not
            (lambda (binder)
              (eq (core-binder-visibility binder) :implicit))
            binders))
         (explicit
           (remove-if-not
            (lambda (binder)
              (eq (core-binder-visibility binder) :explicit))
            binders))
         (prefix
           (cond
             (implicit
              (format nil "<~{~A~^, ~}> "
                      (mapcar #'repl-format-binder implicit)))
             (t "")))
         (explicit-text
           (cond
             ((null explicit) "")
             ((and (= 1 (length explicit))
                   (let ((name (core-binder-name (first explicit))))
                     (or (null name)
                         (zerop (length name))
                         (char= (char name 0) #\$))))
              (format nil "~A -> "
                      (repl-format-binder (first explicit))))
             (t
              (format nil "(~{~A~^, ~}) -> "
                      (mapcar #'repl-format-binder explicit)))))
         (result (concatenate 'string
                              prefix
                              explicit-text
                              (repl-format-annotated-type
                               (core-pi-group-result term)
                               (core-effective-pi-result-multiplicity term))))
         (outer-multiplicity (core-pi-group-multiplicity term)))
    (if (eq outer-multiplicity :default)
        result
        (format nil "~A(~A)"
                (repl-multiplicity-prefix outer-multiplicity)
                result))))

(defun repl-format-choice (term)
  (let ((constructors (core-choice-constructors term)))
    (if (null constructors)
        "choice {}"
        (format nil "choice { ~{~A~^, ~} }"
                (loop for constructor in constructors
                      collect (let ((name (core-constructor-spec-name constructor))
                                    (payloads
                                      (core-constructor-spec-payload-types
                                       constructor)))
                                (if (null payloads)
                                    name
                                    (format nil "~A(~{~A~^, ~})"
                                            name
                                            (mapcar #'repl-format-core-term
                                                    payloads)))))))))

(defun repl-format-record-type (term)
  (format nil "{ ~{~A~^, ~} }"
          (loop for field in (core-record-type-fields term)
                collect (let ((name (core-field-name field))
                              (type (core-field-type field))
                              (multiplicity
                                (core-effective-field-multiplicity field)))
                          (format nil "~A: ~A"
                                  name
                                  (repl-format-annotated-type
                                   type multiplicity))))))

(defun repl-format-core-term (term)
  (cond
    ((core-global-p term)
     (repl-shorten-global-id (core-global-id term)))
    ((core-universe-p term)
     "Type")
    ((core-var-p term)
     (format nil "_~D" (core-var-index term)))
    ((core-pi-group-p term)
     (repl-format-pi-group term))
    ((core-lam-group-p term)
     (format nil "~S" (core-term->s-expression term)))
    ((core-app-group-p term)
     (format nil "~A(~{~A~^, ~})"
             (let ((function (core-app-group-function term)))
               (if (core-pi-group-p function)
                   (format nil "(~A)" (repl-format-core-term function))
                   (repl-format-core-term function)))
             (mapcar #'repl-format-core-term
                     (core-app-group-arguments term))))
    ((core-constructor-p term)
     (let ((name (core-constructor-name term))
           (arguments (core-constructor-arguments term)))
       (if (null arguments)
           name
       (format nil "~A(~{~A~^, ~})"
               name
               (mapcar #'repl-format-core-term arguments)))))
    ((core-choice-p term)
     (repl-format-choice term))
    ((core-record-type-p term)
     (repl-format-record-type term))
    ((core-newtype-p term)
     (repl-format-core-term (core-newtype-underlying term)))
    ((core-multiplicity-p term)
     (repl-format-annotated-type (core-multiplicity-type term)
                                 (core-multiplicity-kind term)))
    ((core-projection-p term)
     (format nil "~A.~A"
             (repl-format-core-term (core-projection-object term))
             (core-projection-key term)))
    ((core-coerce-p term)
     (repl-format-core-term (core-coerce-type term)))
    ((core-literal-p term)
     (case (core-literal-kind term)
       (:integer (format nil "~D" (core-literal-value term)))
       (:float (format nil "~A" (core-literal-value term)))
       (:string (format nil "~S" (core-literal-value term)))
       (:character (oracle-format-character (core-literal-value term)))
       (otherwise (format nil "~S" (core-literal-value term)))))
    ((core-equal-p term)
     (format nil "Equal(~A, ~A)"
             (repl-format-core-term (core-equal-left term))
             (repl-format-core-term (core-equal-right term))))
    ((core-refl-p term)
     "Refl")
    ((core-acc-p term)
     (format nil "Acc(~A, ~A)"
             (repl-format-core-term (core-acc-relation term))
             (repl-format-core-term (core-acc-index term))))
    (t
     (format nil "~S" (core-term->s-expression term)))))

(defun repl-read-source-file (path)
  (with-open-file (stream path
                          :direction :input
                          :external-format :utf-8)
    (let ((content (make-string (file-length stream))))
      (read-sequence content stream)
      content)))

(defun repl-session-source (session)
  (with-output-to-string (stream)
    (let ((first-p t))
      (dolist (entry (repl-session-entries session))
        (unless first-p
          (terpri stream))
        (setf first-p nil)
        (write-string (repl-entry-source entry) stream)))))

(defun repl-parse-source (source)
  (let ((program nil)
        (program-condition nil))
    (handler-case
        (setf program (parse-program-raw source))
      (lexer-error (condition)
        (setf program-condition condition))
      (parser-error (condition)
        (setf program-condition condition)))
    (if program
        (values :program program nil)
        (let ((expression nil)
              (expression-condition nil))
          (handler-case
              (setf expression (parse-expression-raw source))
            (lexer-error (condition)
              (setf expression-condition condition))
            (parser-error (condition)
              (setf expression-condition condition)))
          (if expression
              (values :expression expression nil)
              (values nil nil
                      (repl-condition->diagnostic
                       (if (repl-definition-like-source-p source)
                           program-condition
                           (or expression-condition
                               program-condition)))))))))

(defun repl-parse-program-source (source)
  (handler-case
      (values (parse-program-raw source) nil)
    (lexer-error (condition)
      (values nil (lexer-error->diagnostic condition)))
    (parser-error (condition)
      (values nil (parser-error->diagnostic condition)))))

(defun repl-check-session-program (session program)
  (check-program-in-project
   program
   (repl-session-module-name session)
   (or (repl-session-project-root session) (uiop:getcwd))))

(defun repl-identifier-char-p (character)
  (or (alphanumericp character)
      (char= character #\_)))

(defun repl-definition-like-source-p (source)
  (let ((trimmed (repl-trim source)))
    (or (some (lambda (keyword)
                (and (>= (length trimmed) (length keyword))
                     (string= keyword trimmed
                              :end2 (length keyword))))
              '("import" "export" "oracle" "mutual"))
        (let ((length (length trimmed)))
          (and (plusp length)
               (or (alpha-char-p (char trimmed 0))
                   (char= (char trimmed 0) #\_))
               (let ((index 0))
                 (loop while (and (< index length)
                                  (repl-identifier-char-p
                                   (char trimmed index)))
                       do (incf index))
                 (let ((rest (string-left-trim
                              '(#\Space #\Tab)
                              (subseq trimmed index))))
                   (and (plusp (length rest))
                        (or (char= (char rest 0) #\:)
                            (char= (char rest 0) #\=)
                            (and (>= (length rest) 2)
                                 (string= "<-" rest :end2 2)))))))))))

(defun repl-delimiters-open-p (source)
  (let ((stack nil)
        (in-string nil)
        (escaped nil)
        (in-comment nil)
        (length (length source))
        (index 0))
    (loop while (< index length)
          do (let ((character (char source index)))
               (cond
                 (in-comment
                  (when (char= character #\NewLine)
                    (setf in-comment nil)))
                 (in-string
                  (cond
                    (escaped (setf escaped nil))
                    ((char= character #\\) (setf escaped t))
                    ((char= character #\") (setf in-string nil))))
                 ((and (char= character #\/)
                       (< (1+ index) length)
                       (char= (char source (1+ index)) #\/))
                  (setf in-comment t)
                  (incf index))
                 ((char= character #\")
                  (setf in-string t))
                 ((member character '(#\( #\[ #\{))
                  (push character stack))
                 ((member character '(#\) #\] #\}))
                  (if stack
                      (pop stack)
                      (return-from repl-delimiters-open-p nil)))))
             (incf index))
    (and (not in-string) (not (null stack)))))

(defun repl-parser-eof-error-p (condition)
  (and (typep condition 'parser-error)
       (eq (token-kind (parser-error-token condition)) :eof)))

(defun repl-source-incomplete-p (source)
  (when (repl-delimiters-open-p source)
    (return-from repl-source-incomplete-p t))
  (let ((program nil)
        (program-condition nil))
    (handler-case
        (setf program (parse-program-raw source))
      (lexer-error (condition)
        (setf program-condition condition))
      (parser-error (condition)
        (setf program-condition condition)))
    (if program
        (let ((items (surface-program-items program)))
          (and items
               (surface-signature-p (car (last items)))))
        (let ((expression nil)
              (expression-condition nil))
          (handler-case
              (setf expression (parse-expression-raw source))
            (lexer-error (condition)
              (setf expression-condition condition))
            (parser-error (condition)
              (setf expression-condition condition)))
          (cond
            (expression nil)
            ((repl-parser-eof-error-p program-condition) t)
            ((repl-parser-eof-error-p expression-condition) t)
            (t nil))))))

(defun repl-defined-names (program)
  (let ((names nil))
    (dolist (item (surface-program-items program))
      (cond
        ((surface-binding-p item)
         (push (surface-binding-name item) names))
        ((surface-namespace-p item)
         (let ((target (surface-namespace-target item)))
           (when (surface-variable-p target)
             (push (surface-variable-name target) names))))))
    (nreverse names)))

(defun repl-expression-program (session expression name)
  (let* ((program (parse-program-raw (repl-session-source session)))
         (items (surface-program-items program))
         (binding
           (make-surface-binding
            :name name
            :annotation nil
            :value expression
            :recursive-p nil
            :span (surface-span expression)))
         (export-index
           (position-if
            (lambda (item)
              (or (surface-export-p item)
                  (surface-export-impl-p item)))
            items))
         (combined
           (if export-index
               (append (subseq items 0 export-index)
                       (list binding)
                       (subseq items export-index))
               (append items (list binding)))))
    (make-surface-program
     :items combined
     :span (surface-program-span program))))

(defun repl-definition-type-string (checked-program id module-name)
  (let* ((definition
           (find id (checked-program-definitions checked-program)
                 :key #'core-definition-id
                 :test #'string=))
         (signature
           (when definition (core-definition-signature definition)))
         (global-env (checked-program-global-env checked-program))
         (type-term
           (when signature
             (handler-case
                 (readback-value
                  (eval-core signature nil global-env) 0)
               (error () signature)))))
    (if type-term
        (let ((*repl-format-module-name* module-name))
          (repl-format-core-term type-term))
        "?")))

(defun repl-check-expression (session expression)
  (let* ((name (format nil "__repl_expr_~D"
                       (incf (repl-session-counter session))))
         (program (repl-expression-program session expression name)))
    (values (repl-check-session-program session program)
            name)))

(defun repl-print-expression-type (session expression)
  (multiple-value-bind (checked name)
      (repl-check-expression session expression)
    (if (diagnostic-p checked)
        (repl-print-diagnostic checked (repl-session-error-output session))
        (let ((id (format nil "~A:~A"
                          (repl-session-module-name session) name)))
          (repl-write-line (repl-session-output session)
                           "~A"
                           (repl-definition-type-string
                            checked id (repl-session-module-name session)))))))

(defun repl-evaluate-expression (session expression)
  (multiple-value-bind (checked name)
      (repl-check-expression session expression)
    (if (diagnostic-p checked)
        (repl-print-diagnostic checked (repl-session-error-output session))
        (let* ((module-name (repl-session-module-name session))
               (id (format nil "~A:~A" module-name name))
               (type-string
                 (repl-definition-type-string checked id module-name)))
          (handler-case
              (let* ((erased-program (erase-program checked))
                     (erased-definition
                       (find id
                             (erased-program-definitions erased-program)
                             :key #'erased-definition-id
                             :test #'string=)))
                (if (null erased-definition)
                    (repl-write-line (repl-session-output session)
                                     "(type-level) ~A" type-string)
                    (let ((value
                            (eval-erased-term
                             (erased-definition-body erased-definition)
                             erased-program
                             nil)))
                      (repl-write-line (repl-session-output session)
                                       "~A: ~A"
                                       (oracle-format-value value)
                                       type-string))))
            (erasure-error (condition)
              (repl-print-diagnostic
               (erasure-error->diagnostic condition)
               (repl-session-error-output session)))
            (runtime-error (condition)
              (repl-print-diagnostic
               (runtime-error->diagnostic condition)
               (repl-session-error-output session)))
            (core-type-error (condition)
              (repl-print-diagnostic
               (core-type-error->diagnostic condition)
               (repl-session-error-output session)))
            (core-definition-error (condition)
              (repl-print-diagnostic
               (core-definition-error->diagnostic condition)
               (repl-session-error-output session)))
            (core-eval-error (condition)
              (repl-print-diagnostic
               (core-eval-error->diagnostic condition)
               (repl-session-error-output session)))
            (core-syntax-error (condition)
              (repl-print-diagnostic
               (core-syntax-error->diagnostic condition)
               (repl-session-error-output session))))))))

(defun repl-write-run-result (session result)
  (cond
    ((diagnostic-p result)
     (repl-print-diagnostic result (repl-session-error-output session)))
    ((rt-handle-p result)
     (if (eq (rt-handle-state result) :done)
         (repl-write-line (repl-session-output session)
                          "exited with code ~D"
                          (or (rt-handle-exit-code result) 0))
         (repl-write-line (repl-session-output session)
                          "~A"
                          (oracle-format-value result))))
    (t
     (repl-write-line (repl-session-output session)
                      "~A"
                      (oracle-format-value result)))))

(defun repl-with-world-entry-type-p (type global-env)
  (and type
       (sem-pi-group-p type)
       (let* ((pi-term (sem-pi-group-term type))
              (binders (core-pi-group-binders pi-term)))
         (and (= 1 (length binders))
              (eq (core-effective-binder-multiplicity (first binders))
                  :affine)
              (multiple-value-bind (ok reason)
                  (convert-type
                   (instantiate-pi-domain type nil)
                   (eval-core (osworld-reference-type "Ready")
                              nil global-env))
                (declare (ignore reason))
                ok)))))

(defun repl-run-with-world-expression (session expression)
  (multiple-value-bind (checked name)
      (repl-check-expression session expression)
    (if (diagnostic-p checked)
        (repl-print-diagnostic checked (repl-session-error-output session))
        (let* ((module-name (repl-session-module-name session))
               (id (format nil "~A:~A" module-name name))
               (definition
                 (find id (checked-program-definitions checked)
                       :key #'core-definition-id
                       :test #'string=))
               (global-env (checked-program-global-env checked))
               (signature
                 (when definition (core-definition-signature definition)))
               (type
                 (when signature
                   (handler-case (eval-core signature nil global-env)
                     (core-eval-error () nil)))))
          (unless (repl-with-world-entry-type-p type global-env)
            (repl-print-diagnostic
             (make-diagnostic
              :phase :repl
              :code :with-world-entry-type
              :message
              ":with-world expects an expression of type affine OSWorld(Ready) -> R")
             (repl-session-error-output session))
            (return-from repl-run-with-world-expression))
          (handler-case
              (let* ((erased-program (erase-program checked))
                     (erased-definition
                       (find id
                             (erased-program-definitions erased-program)
                             :key #'erased-definition-id
                             :test #'string=)))
                (if (null erased-definition)
                    (repl-write-line
                     (repl-session-error-output session)
                     ":with-world expression has no runtime representation")
                    (let* ((handle
                             (make-rt-handle
                              :token "repl-os-world-0"
                              :representation :os-world
                              :state :ready))
                           (argument
                             (make-erased-runtime-value :value handle))
                           (value
                             (eval-erased-term
                              (make-erased-app
                               :function
                               (erased-definition-body erased-definition)
                               :arguments (list argument))
                              erased-program
                              nil)))
                      (repl-write-run-result session value))))
            (erasure-error (condition)
              (repl-print-diagnostic
               (erasure-error->diagnostic condition)
               (repl-session-error-output session)))
            (runtime-error (condition)
              (repl-print-diagnostic
               (runtime-error->diagnostic condition)
               (repl-session-error-output session)))
            (core-type-error (condition)
              (repl-print-diagnostic
               (core-type-error->diagnostic condition)
               (repl-session-error-output session)))
            (core-definition-error (condition)
              (repl-print-diagnostic
               (core-definition-error->diagnostic condition)
               (repl-session-error-output session)))
            (core-eval-error (condition)
              (repl-print-diagnostic
               (core-eval-error->diagnostic condition)
               (repl-session-error-output session)))
            (core-syntax-error (condition)
              (repl-print-diagnostic
               (core-syntax-error->diagnostic condition)
               (repl-session-error-output session))))))))

(defun repl-execute-definition (session source program)
  (let ((old-entries (repl-session-entries session)))
    (setf (repl-session-entries session)
          (append old-entries
                  (list (make-repl-entry :kind :interactive :source source))))
    (multiple-value-bind (full-program parse-diagnostic)
        (repl-parse-program-source (repl-session-source session))
      (if parse-diagnostic
          (progn
            (setf (repl-session-entries session) old-entries)
            (repl-print-diagnostic parse-diagnostic
                                   (repl-session-error-output session)))
          (let ((result (repl-check-session-program session full-program)))
            (if (diagnostic-p result)
                (progn
                  (setf (repl-session-entries session) old-entries)
                  (repl-print-diagnostic result
                                         (repl-session-error-output session)))
                (let ((names (repl-defined-names program)))
                  (if names
                      (repl-write-line (repl-session-output session)
                                       "defined ~{~A~^, ~}" names)
                      (repl-write-line (repl-session-output session) "ok")))))))))

(defun repl-execute-pending (session source)
  (multiple-value-bind (kind parsed diagnostic)
      (repl-parse-source source)
    (cond
      (diagnostic
       (repl-print-diagnostic diagnostic (repl-session-error-output session)))
      ((eq kind :program)
       (repl-execute-definition session source parsed))
      ((eq kind :expression)
       (repl-evaluate-expression session parsed)))))

(defun repl-split-words (string)
  (let ((words nil)
        (start nil)
        (length (length string)))
    (loop for index from 0 below length
          for character = (char string index)
          do (if (member character '(#\Space #\Tab #\Return #\Newline))
                 (when start
                   (push (subseq string start index) words)
                   (setf start nil))
                 (unless start
                   (setf start index))))
    (when start
      (push (subseq string start) words))
    (nreverse words)))

(defun repl-run-session (session arguments)
  (let ((module-name (repl-session-module-name session)))
    (multiple-value-bind (program parse-diagnostic)
        (repl-parse-program-source (repl-session-source session))
      (if parse-diagnostic
          (repl-print-diagnostic parse-diagnostic
                                 (repl-session-error-output session))
          (let ((checked (repl-check-session-program session program)))
            (if (diagnostic-p checked)
                (repl-print-diagnostic checked
                                       (repl-session-error-output session))
                (let ((result
                        (run-checked-program checked module-name "main"
                                             :args arguments)))
                  (when (and (diagnostic-p result)
                             (eq (diagnostic-code result) :entry-not-found)
                             (repl-session-project-root session))
                    (setf result
                          (run-project (repl-session-project-root session)
                                       :args arguments)))
                  (repl-write-run-result session result))))))))

(defun repl-resolve-path (session path)
  (let ((pathname (pathname path)))
    (if (or (uiop:absolute-pathname-p pathname)
            (null (repl-session-project-root session)))
        pathname
        (merge-pathnames
         pathname
         (uiop:ensure-directory-pathname
          (repl-session-project-root session))))))

(defun repl-load-file (session path)
  (let ((resolved (repl-resolve-path session (repl-trim path)))
        (old-entries (repl-session-entries session)))
    (handler-case
        (let* ((source (repl-read-source-file resolved))
               (entry (make-repl-entry
                       :kind :file
                       :path resolved
                       :source source)))
          (setf (repl-session-entries session)
                (append old-entries (list entry)))
          (multiple-value-bind (full-program parse-diagnostic)
              (repl-parse-program-source (repl-session-source session))
            (if parse-diagnostic
                (progn
                  (setf (repl-session-entries session) old-entries)
                  (repl-print-diagnostic parse-diagnostic
                                         (repl-session-error-output session)))
                (let ((result (repl-check-session-program session full-program)))
                  (if (diagnostic-p result)
                      (progn
                        (setf (repl-session-entries session) old-entries)
                        (repl-print-diagnostic result
                                               (repl-session-error-output session)))
                      (repl-write-line (repl-session-output session)
                                       "loaded ~A" path))))))
      (error (condition)
        (repl-write-line (repl-session-error-output session)
                         "cannot read ~A: ~A" path condition)))))

(defun repl-reload-files (session)
  (let ((old-entries (repl-session-entries session))
        (new-entries nil)
        (failed nil))
    (handler-case
        (dolist (entry old-entries)
          (push (if (eq (repl-entry-kind entry) :file)
                    (make-repl-entry
                     :kind :file
                     :path (repl-entry-path entry)
                     :source (repl-read-source-file
                              (repl-entry-path entry)))
                    entry)
                new-entries))
      (error (condition)
        (setf failed condition)))
    (if failed
        (repl-write-line (repl-session-error-output session)
                         "cannot reload: ~A" failed)
        (let ((new-entries (nreverse new-entries)))
          (setf (repl-session-entries session) new-entries)
          (multiple-value-bind (full-program parse-diagnostic)
              (repl-parse-program-source (repl-session-source session))
            (if parse-diagnostic
                (progn
                  (setf (repl-session-entries session) old-entries)
                  (repl-print-diagnostic parse-diagnostic
                                         (repl-session-error-output session)))
                (let ((result (repl-check-session-program session full-program)))
                  (if (diagnostic-p result)
                      (progn
                        (setf (repl-session-entries session) old-entries)
                        (repl-print-diagnostic result
                                               (repl-session-error-output session)))
                      (repl-write-line (repl-session-output session)
                                       "reloaded")))))))))

(defun repl-command-line-p (line)
  (let ((trimmed (repl-trim line)))
    (and (plusp (length trimmed))
         (char= (char trimmed 0) #\:))))

(defun repl-parse-command (line)
  (let* ((trimmed (repl-trim line))
         (length (length trimmed))
         (index 0))
    (loop while (and (< index length)
                     (not (member (char trimmed index)
                                  '(#\Space #\Tab))))
          do (incf index))
    (values (string-downcase (subseq trimmed 0 index))
            (repl-trim (subseq trimmed index)))))

(defun repl-help (session)
  (let ((stream (repl-session-output session)))
    (repl-write-line stream ":help               show this help")
    (repl-write-line stream ":type <expr>        show inferred type")
    (repl-write-line stream ":load <path>        load a source file into the session")
    (repl-write-line stream ":reload             reload loaded files")
    (repl-write-line stream ":run [args...]      run session main (or project main)")
    (repl-write-line stream ":with-world <expr>  run expression with a fresh OSWorld(Ready)")
    (repl-write-line stream ":reset              clear session definitions")
    (repl-write-line stream ":paste              paste multi-line input, finish with .")
    (repl-write-line stream ":quit               exit the REPL")))

(defun repl-handle-command (session command argument)
  (cond
    ((member command '(":quit" ":exit") :test #'string=)
     (values t t))
    ((member command '(":help" ":h") :test #'string=)
     (repl-help session)
     (values t nil))
    ((string= command ":type")
     (if (zerop (length argument))
         (repl-write-line (repl-session-error-output session)
                          ":type requires an expression")
         (let ((parsed nil)
               (condition nil))
           (handler-case
               (setf parsed (parse-expression-raw argument))
             (lexer-error (error)
               (setf condition error))
             (parser-error (error)
               (setf condition error)))
           (if condition
               (repl-print-diagnostic
                (repl-condition->diagnostic condition)
                (repl-session-error-output session))
               (repl-print-expression-type session parsed))))
     (values t nil))
    ((string= command ":load")
     (if (zerop (length argument))
         (repl-write-line (repl-session-error-output session)
                          ":load requires a path")
         (repl-load-file session argument))
     (values t nil))
    ((string= command ":reload")
     (repl-reload-files session)
     (values t nil))
    ((string= command ":reset")
     (setf (repl-session-entries session) nil
           (repl-session-counter session) 0)
     (repl-write-line (repl-session-output session) "reset")
     (values t nil))
    ((string= command ":run")
     (repl-run-session session (repl-split-words argument))
     (values t nil))
    ((string= command ":with-world")
     (let* ((expression-source
              (if (zerop (length argument)) "main" argument))
            (parsed nil)
            (condition nil))
       (handler-case
           (setf parsed (parse-expression-raw expression-source))
         (lexer-error (error)
           (setf condition error))
         (parser-error (error)
           (setf condition error)))
       (if condition
           (repl-print-diagnostic
            (repl-condition->diagnostic condition)
            (repl-session-error-output session))
           (repl-run-with-world-expression session parsed)))
     (values t nil))
    ((string= command ":paste")
     (values t nil :paste))
    (t
     (repl-write-line (repl-session-error-output session)
                      "unknown command ~A; use :help" command)
     (values t nil))))

(defun run-repl (&key (input *standard-input*)
                      (output *standard-output*)
                      (error-output *error-output*)
                      (prompt-p t)
                      (project-root ".")
                      (module-name "main"))
  (let ((*standard-input* input)
        (*standard-output* output)
        (*error-output* error-output)
        (session (make-repl-session
                  :module-name module-name
                  :entries nil
                  :project-root project-root
                  :output output
                  :error-output error-output
                  :counter 0)))
    (block repl-loop
      (let ((pending nil)
            (paste-p nil))
        (loop
          (when prompt-p
            (write-string (if (or pending paste-p) "...     " "castam> ")
                          output)
            (finish-output output))
          (let ((line (read-line input nil nil)))
            (when (null line)
              (when pending
                (repl-execute-pending session pending))
              (return-from repl-loop 0))
          (cond
            (paste-p
             (if (string= (repl-trim line) ".")
                 (progn
                   (when pending
                     (repl-execute-pending session pending))
                   (setf pending nil
                         paste-p nil))
                 (setf pending
                       (concatenate 'string
                                    (or pending "")
                                    line
                                    (string #\Newline)))))
            (pending
             (if (string= (repl-trim line) "")
                 (progn
                   (setf pending nil)
                   (repl-write-line error-output "input cancelled"))
                 (let ((candidate
                         (concatenate 'string
                                      pending
                                      line
                                      (string #\Newline))))
                   (if (repl-source-incomplete-p candidate)
                       (setf pending candidate)
                       (progn
                         (setf pending nil)
                         (repl-execute-pending session candidate))))))
            (t
             (let ((trimmed (repl-trim line)))
               (cond
                 ((zerop (length trimmed)) nil)
                 ((repl-command-line-p line)
                  (multiple-value-bind (command argument)
                      (repl-parse-command line)
                    (multiple-value-bind (handled stop paste)
                        (repl-handle-command session command argument)
                      (declare (ignore handled))
                      (when paste
                        (setf paste-p t
                              pending nil))
                      (when stop
                        (return-from repl-loop 0)))))
                 (t
                  (let ((candidate
                          (concatenate 'string
                                       line
                                       (string #\Newline))))
                    (if (repl-source-incomplete-p candidate)
                        (setf pending candidate)
                        (repl-execute-pending session candidate))))))))))))))
