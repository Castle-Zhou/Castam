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
  counter
  history
  cached-source
  cached-program
  cached-erased-definitions)

(defun repl-invalidate-cache (session)
  (setf (repl-session-cached-source session) nil
        (repl-session-cached-program session) nil
        (repl-session-cached-erased-definitions session) nil))

(defun repl-update-program-cache (session source program)
  (setf (repl-session-cached-source session) source
        (repl-session-cached-program session) program
        (repl-session-cached-erased-definitions session) nil))

(defun repl-erased-definition-cache (session)
  (or (repl-session-cached-erased-definitions session)
      (setf (repl-session-cached-erased-definitions session)
            (make-hash-table :test #'eq))))

(defun repl-ensure-cached-program (session)
  (or (repl-session-cached-program session)
      (let* ((source (repl-session-source session))
             (program (parse-program-raw source)))
        (setf (repl-session-cached-source session) source
              (repl-session-cached-program session) program)
        program)))

(defparameter *repl-format-module-name* "main")
(defvar *repl-binder-scope* nil)
(defvar *meta-display-table* nil)
(defvar *meta-display-counter* 0)

(defun repl-meta-display-label (cell)
  (if *meta-display-table*
      (or (gethash cell *meta-display-table*)
          (setf (gethash cell *meta-display-table*)
                (incf *meta-display-counter*)))
      (meta-cell-id cell)))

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
  (write-diagnostic-report diagnostic stream))

(defun repl-shorten-global-id (id)
  (let ((colon (position #\: id :from-end t)))
    (if colon
        (subseq id (1+ colon))
        id)))

(defun repl-multiplicity-prefix (multiplicity)
  (case multiplicity
    (:affine "affine ")
    (:linear "linear ")
    (:erased "erase ")
    (otherwise "")))

(defun repl-core-level-integer (term)
  (cond
    ((and (core-global-p term)
          (string= (core-global-id term) "std:Z"))
     0)
    ((core-app-group-p term)
     (let ((function (core-app-group-function term))
           (arguments (core-app-group-arguments term)))
       (cond
         ((and (core-global-p function)
               (string= (core-global-id function) "std:S")
               (= 1 (length arguments)))
          (let ((argument (repl-core-level-integer (first arguments))))
            (and argument (1+ argument))))
         ((and (core-global-p function)
               (string= (core-global-id function) "std:levelMax")
               (= 2 (length arguments)))
          (let ((left (repl-core-level-integer (first arguments)))
                (right (repl-core-level-integer (second arguments))))
            (and left right (max left right))))
         (t nil))))
    ((core-constructor-p term)
     (let ((name (core-constructor-name term))
           (arguments (core-constructor-arguments term)))
       (cond
         ((and (string= name "Z") (null arguments)) 0)
         ((and (string= name "S") (= 1 (length arguments)))
          (let ((argument (repl-core-level-integer (first arguments))))
            (and argument (1+ argument))))
         (t nil))))
    (t nil)))

(defun repl-doc-delimited (open close docs &key inner-space expand)
  (if (null docs)
      (fconcat (ftext open) (ftext close))
      (let* ((edge (cond
                     (expand (fhardline))
                     (inner-space (fline))
                     (t (fsoftline))))
             (separator (fconcat (ftext ",") (if expand (fhardline) (fline))))
             (doc (fconcat
                   (ftext open)
                   (fnest 2
                          (fconcat edge (fjoin separator docs)))
                   edge
                   (ftext close))))
        (if expand doc (fgroup doc)))))

(defun repl-annotated-type-doc (term multiplicity)
  (fconcat (ftext (repl-multiplicity-prefix multiplicity))
           (repl-core-term-doc term)))

(defun core-term-mentions-var-p (term target-index)
  (when term
    (let ((found nil))
      (core-walk
       term
       (lambda (var depth)
         (when (= (core-var-index var) (+ target-index depth))
           (setf found t))
         var)
       0)
      found)))

(defun repl-binder-referenced-in-tail-p (index binders tail-term)
  (or (loop for later in (nthcdr (1+ index) binders)
            for offset from 0
            thereis (core-term-mentions-var-p
                     (core-binder-type later) offset))
      (core-term-mentions-var-p tail-term (- (length binders) 1 index))))

(defun repl-synthesize-binder-name (raw-name scope)
  (let* ((stripped
           (if (and (stringp raw-name) (plusp (length raw-name)))
               (loop for prefix in '("$acc-" "$wf-" "$branch-" "$pattern-"
                                     "$constructor-" "$")
                     when (and (>= (length raw-name) (length prefix))
                               (string= raw-name prefix
                                        :end1 (length prefix)))
                       return (subseq raw-name (length prefix))
                     finally (return raw-name))
               ""))
         (base (if (and (plusp (length stripped))
                        (alpha-char-p (char stripped 0)))
                   stripped
                   "x")))
    (if (not (member base scope :test #'equal))
        base
        (let* ((alpha-end
                 (or (position-if-not #'alpha-char-p base)
                     (length base)))
               (stem (if (plusp alpha-end)
                         (subseq base 0 alpha-end)
                         "x")))
          (loop for suffix from 0
                for candidate = (format nil "~A~D" stem suffix)
                unless (member candidate scope :test #'equal)
                  return candidate)))))

(defun repl-binder-anonymous-p (binder)
  (let ((name (core-binder-name binder)))
    (or (null name)
        (zerop (length name))
        (char= (char name 0) #\$))))

(defun repl-binder-doc (binder &optional display-name)
  (let* ((name (or display-name (core-binder-name binder)))
         (type (core-binder-type binder))
         (multiplicity
           (if (eq (core-binder-visibility binder) :implicit)
               (core-binder-multiplicity binder)
               (core-effective-binder-multiplicity binder))))
    (if (and (null display-name) (repl-binder-anonymous-p binder))
        (repl-annotated-type-doc type multiplicity)
        (fconcat (ftext name) (ftext ": ")
                 (repl-annotated-type-doc type multiplicity)))))

(defun repl-pi-group-doc (term &key force-explicit-parens)
  (let* ((all-binders (core-pi-group-binders term))
         (result-term (core-pi-group-result term))
         (implicit-docs nil)
         (explicit-docs nil)
         (implicit-binders nil)
         (explicit-binders nil)
         (explicit-anonymous-flags nil)
         (scope *repl-binder-scope*))
    (loop for binder in all-binders
          for index from 0
          do (let* ((hidden-role-p
                      (member (core-binder-role binder)
                              '(:dictionary :proof)))
                    (anonymous-p (repl-binder-anonymous-p binder))
                    (display-name
                      (cond
                        (hidden-role-p nil)
                        ((not anonymous-p) (core-binder-name binder))
                        ((repl-binder-referenced-in-tail-p
                          index all-binders result-term)
                         (repl-synthesize-binder-name
                          (core-binder-name binder) scope))
                        (t nil))))
               (unless hidden-role-p
                 (let ((doc (let ((*repl-binder-scope* scope))
                              (repl-binder-doc binder display-name))))
                   (if (eq (core-binder-visibility binder) :implicit)
                       (progn
                         (push doc implicit-docs)
                         (push binder implicit-binders))
                       (progn
                         (push doc explicit-docs)
                         (push binder explicit-binders)
                         (push (null display-name)
                               explicit-anonymous-flags)))))
               (setf scope (cons display-name scope))))
    (setf implicit-docs (nreverse implicit-docs)
          explicit-docs (nreverse explicit-docs)
          implicit-binders (nreverse implicit-binders)
          explicit-binders (nreverse explicit-binders)
          explicit-anonymous-flags (nreverse explicit-anonymous-flags))
    (let* ((merge-p (and implicit-docs
                         (null explicit-docs)
                         (core-pi-group-p result-term)))
           (prefix
             (if implicit-docs
                 (repl-doc-delimited "<" ">" implicit-docs)
                 (fempty)))
           (result-doc
             (let ((*repl-binder-scope* scope))
               (if merge-p
                   (repl-pi-group-doc result-term
                                      :force-explicit-parens t)
                   (repl-annotated-type-doc
                    result-term
                    (core-effective-pi-result-multiplicity term)))))
           (outer-multiplicity (core-pi-group-multiplicity term))
           (body
             (if merge-p
                 (fgroup (fconcat prefix result-doc))
                 (let ((explicit-text
                         (cond
                           ((null explicit-docs)
                            (ftext "() ->"))
                           ((and (not force-explicit-parens)
                                 (null implicit-docs)
                                 (= 1 (length explicit-binders))
                                 (first explicit-anonymous-flags))
                            (fconcat (first explicit-docs)
                                     (ftext " ->")))
                           (t
                            (fconcat
                             (repl-doc-delimited "(" ")" explicit-docs)
                             (ftext " ->"))))))
                   (fconcat
                    (fgroup (fconcat prefix explicit-text))
                    (fgroup
                     (fnest 2
                            (fconcat (fline)
                                     result-doc))))))))
      (if (eq outer-multiplicity :default)
          body
          (fconcat (ftext (repl-multiplicity-prefix outer-multiplicity))
                   (ftext "(")
                   body
                   (ftext ")"))))))

(defun repl-lam-group-doc (term)
  (let ((all-binders (core-lam-group-binders term))
        (body-term (core-lam-group-body term))
        (scope *repl-binder-scope*)
        (implicit-docs nil)
        (explicit-docs nil))
    (loop for binder in all-binders
          for index from 0
          do (let* ((hidden-role-p
                      (member (core-binder-role binder) '(:dictionary :proof)))
                    (anonymous-p (repl-binder-anonymous-p binder))
                    (display-name
                      (cond
                        (hidden-role-p nil)
                        ((not anonymous-p) (core-binder-name binder))
                        ((repl-binder-referenced-in-tail-p
                          index all-binders body-term)
                         (repl-synthesize-binder-name
                          (core-binder-name binder) scope))
                        (t nil))))
               (unless hidden-role-p
                 (let ((doc (let ((*repl-binder-scope* scope))
                              (repl-binder-doc binder display-name))))
                   (if (eq (core-binder-visibility binder) :implicit)
                       (push doc implicit-docs)
                       (push doc explicit-docs))))
               (setf scope (cons display-name scope))))
    (setf implicit-docs (nreverse implicit-docs)
          explicit-docs (nreverse explicit-docs))
    (let* ((prefix
             (if implicit-docs
                 (repl-doc-delimited "<" ">" implicit-docs)
                 (fempty)))
           (parameters
             (fconcat
              (repl-doc-delimited "(" ")" explicit-docs)
              (ftext " =>")))
           (body
             (let ((*repl-binder-scope* scope))
               (repl-core-term-doc body-term))))
      (fconcat
       (fgroup (fconcat prefix parameters))
       (fgroup
        (fnest 2 (fconcat (fline) body)))))))

(defun repl-record-value-doc (term)
  (let ((entries (core-record-value-entries term)))
    (if (null entries)
        (ftext "{}")
        (repl-doc-delimited
         "{" "}"
         (mapcar (lambda (entry)
                   (fconcat
                    (ftext (core-record-entry-name entry))
                    (ftext " = ")
                    (repl-core-term-doc (core-record-entry-value entry))))
                 entries)
         :inner-space t))))

(defun repl-choice-doc (term)
  (let ((constructors (core-choice-constructors term)))
    (if (null constructors)
        (ftext "choice {}")
        (fconcat
         (ftext "choice ")
         (repl-doc-delimited
          "{" "}"
          (loop for constructor in constructors
                collect (let* ((name (core-constructor-spec-name constructor))
                               (payloads
                                 (core-constructor-spec-payload-types
                                  constructor))
                               (payload-names
                                 (core-constructor-spec-payload-names
                                  constructor))
                               (proof-binders
                                 (core-constructor-spec-proof-binders
                                  constructor))
                               (scope *repl-binder-scope*)
                               (payload-docs nil))
                          (loop for payload in payloads
                                for index from 0
                                for raw-name = (and (< index (length payload-names))
                                                    (nth index payload-names))
                                do (let* ((referenced-p
                                            (and proof-binders
                                                 (loop for pb in proof-binders
                                                       for j from 0
                                                       thereis
                                                       (core-term-mentions-var-p
                                                        (core-binder-type pb)
                                                        (+ (- (length payloads) 1 index) j)))))
                                          (display-name
                                            (cond
                                              ((and (stringp raw-name)
                                                    (plusp (length raw-name)))
                                               raw-name)
                                              (referenced-p
                                               (repl-synthesize-binder-name
                                                (format nil "$payload~D" index)
                                                scope))
                                              (t nil)))
                                          (type-doc (repl-core-term-doc payload)))
                                     (push (if display-name
                                               (fconcat (ftext display-name)
                                                        (ftext ": ")
                                                        type-doc)
                                               type-doc)
                                           payload-docs)
                                     (setf scope (cons display-name scope))))
                          (setf payload-docs (nreverse payload-docs))
                          (let ((proof-docs
                                  (when proof-binders
                                    (let ((proof-scope scope)
                                          (docs nil))
                                      (dolist (pb proof-binders (nreverse docs))
                                        (let ((*repl-binder-scope* proof-scope))
                                          (push (repl-core-term-doc
                                                 (core-binder-type pb))
                                                docs))
                                        (setf proof-scope
                                              (cons (unless (repl-binder-anonymous-p pb)
                                                      (core-binder-name pb))
                                                    proof-scope)))))))
                            (fconcat
                             (ftext name)
                             (when payload-docs
                               (repl-doc-delimited "(" ")" payload-docs))
                             (when proof-docs
                               (fconcat
                                (ftext " proof ")
                                (repl-doc-delimited "{" "}" proof-docs
                                                    :inner-space t)))))))
          :inner-space t
          :expand (>= (length constructors) 3))))))

(defun repl-record-type-doc (term)
  (let ((fields (core-record-type-fields term))
        (scope *repl-binder-scope*)
        (docs nil))
    (if (null fields)
        (ftext "Unit")
        (progn
          (dolist (field fields)
            (let ((*repl-binder-scope* scope))
              (push (fconcat
                     (ftext (core-field-name field))
                     (ftext ": ")
                     (repl-annotated-type-doc
                      (core-field-type field)
                      (core-effective-field-multiplicity field)))
                    docs))
            (setf scope (cons (core-field-name field) scope)))
          (repl-doc-delimited "{" "}" (nreverse docs)
                              :inner-space t)))))

(defun repl-core-head-global-id (term)
  (cond
    ((core-app-group-p term)
     (let ((function (core-app-group-function term)))
       (and (core-global-p function) (core-global-id function))))
    ((core-global-p term) (core-global-id term))
    (t nil)))

(defun repl-core-nat-integer (term)
  (when (core-constructor-p term)
    (let ((unique-id (core-constructor-unique-id term))
          (arguments (core-constructor-arguments term)))
      (cond
        ((equal unique-id "std:Nat:ctor:Z") 0)
        ((and (equal unique-id "std:Nat:ctor:S")
              (= 1 (length arguments)))
         (let ((inner (repl-core-nat-integer (first arguments))))
           (and inner (1+ inner))))
        (t nil)))))

(defun repl-core-fin-integer (term)
  (when (core-constructor-p term)
    (let* ((owner (core-constructor-owner term))
           (owner-id (repl-core-head-global-id owner))
           (unique-id (core-constructor-unique-id term))
           (name (core-constructor-name term))
           (arguments (core-constructor-arguments term)))
      (when (or (equal unique-id "std:Fin:ctor:FZ")
                (equal unique-id "std:Fin:ctor:FS")
                (and owner-id (string= owner-id "std:Fin")))
        (cond
          ((and (or (equal unique-id "std:Fin:ctor:FZ") (string= name "FZ"))
                (null arguments))
           0)
          ((and (or (equal unique-id "std:Fin:ctor:FS") (string= name "FS"))
                (= 1 (length arguments)))
           (let ((inner (repl-core-fin-integer (first arguments))))
             (and inner (1+ inner))))
          (t nil))))))

(defun repl-core-sequence-family (term)
  (when (core-constructor-p term)
    (let ((id (repl-core-head-global-id (core-constructor-owner term))))
      (when (member id '("std:List" "std:Vect") :test #'string=)
        id))))

(defun repl-core-sequence-elements (term)
  (let ((family (repl-core-sequence-family term))
        (current term)
        (elements nil)
        (count 0))
    (unless family
      (return-from repl-core-sequence-elements (values nil nil)))
    (loop
      (unless (and (core-constructor-p current)
                   (equal (repl-core-sequence-family current) family))
        (return (values nil nil)))
      (let ((name (core-constructor-name current))
            (arguments (core-constructor-arguments current)))
        (cond
          ((and (string= name "Nil") (null arguments))
           (return (values (nreverse elements) t)))
          ((and (string= name "Cons") (= 2 (length arguments)))
           (when (>= count 100000)
             (return (values nil nil)))
           (incf count)
           (push (first arguments) elements)
           (setf current (second arguments)))
          (t (return (values nil nil))))))))

(defun repl-core-term-doc (term)
  (cond
    ((core-global-p term)
     (ftext (repl-shorten-global-id (core-global-id term))))
    ((core-universe-p term)
     (let ((level-term (core-universe-level term))
           (integer (repl-core-level-integer (core-universe-level term))))
       (cond
         ((eql integer 0) (ftext "Type"))
         (integer (ftext (format nil "TypeUniverse(~D)" integer)))
         (t (fconcat (ftext "TypeUniverse(")
                     (repl-core-term-doc level-term)
                     (ftext ")"))))))
    ((core-var-p term)
     (let* ((index (core-var-index term))
            (name (nth index *repl-binder-scope*)))
       (if (and name (plusp (length name)))
           (ftext name)
           (ftext (format nil "_~D" index)))))
    ((core-pi-group-p term)
     (repl-pi-group-doc term))
    ((core-lam-group-p term)
     (repl-lam-group-doc term))
    ((core-app-group-p term)
     (if (core-equal-application-p term)
         (destructuring-bind (left right) (core-app-group-arguments term)
           (fconcat
            (ftext "Equal")
            (repl-doc-delimited
             "(" ")"
             (list (repl-core-term-doc left)
                   (repl-core-term-doc right)))))
         (let* ((function (core-app-group-function term))
                (function-doc
                  (let ((doc (repl-core-term-doc function)))
                    (if (or (core-pi-group-p function)
                            (core-lam-group-p function))
                        (fconcat (ftext "(") doc (ftext ")"))
                        doc))))
           (fconcat
            function-doc
            (repl-doc-delimited
             "(" ")"
             (mapcar #'repl-core-term-doc (core-app-group-arguments term)))))))
    ((core-constructor-p term)
     (let ((nat (repl-core-nat-integer term)))
       (cond
         (nat
          (ftext (format nil "~D" nat)))
         (t
          (let ((fin (repl-core-fin-integer term)))
            (cond
              (fin
               (ftext (format nil "~D" fin)))
              (t
               (multiple-value-bind (elements ok)
                   (repl-core-sequence-elements term)
                 (cond
                   (ok
                    (repl-doc-delimited
                     "[" "]"
                     (mapcar #'repl-core-term-doc elements)))
                   (t
                    (let ((name (core-constructor-name term))
                          (arguments (core-constructor-arguments term)))
                      (if (null arguments)
                          (ftext name)
                          (fconcat
                           (ftext name)
                           (repl-doc-delimited
                            "(" ")"
                            (mapcar #'repl-core-term-doc arguments)))))))))))))))
    ((core-choice-p term)
     (repl-choice-doc term))
    ((core-record-type-p term)
     (repl-record-type-doc term))
    ((core-record-value-p term)
     (repl-record-value-doc term))
    ((core-newtype-p term)
     (repl-core-term-doc (core-newtype-underlying term)))
    ((core-multiplicity-p term)
     (repl-annotated-type-doc (core-multiplicity-type term)
                              (core-multiplicity-kind term)))
    ((core-projection-p term)
     (fconcat (repl-core-term-doc (core-projection-object term))
              (ftext ".")
              (ftext (core-projection-key term))))
    ((core-coerce-p term)
     (repl-core-term-doc (core-coerce-type term)))
    ((core-literal-p term)
     (ftext
      (case (core-literal-kind term)
        (:integer (format nil "~D" (core-literal-value term)))
        (:float (format nil "~A" (core-literal-value term)))
        (:string (format nil "~S" (core-literal-value term)))
        (:character (oracle-format-character (core-literal-value term)))
        (otherwise (format nil "~S" (core-literal-value term))))))
    ((core-refl-p term)
     (ftext "Refl"))
    ((core-meta-p term)
     (ftext (format nil "?~D"
                    (repl-meta-display-label
                     (core-meta-cell term)))))
    ((core-acc-p term)
     (fconcat
      (ftext "Acc")
      (repl-doc-delimited
       "(" ")"
       (cons (repl-core-term-doc (core-acc-relation term))
             (mapcar #'repl-core-term-doc (core-acc-indices term))))))
    ((core-acc-intro-p term)
     (fconcat
      (ftext "AccIntro")
      (repl-doc-delimited
       "(" ")"
       (list (repl-core-term-doc (core-acc-intro-below term))))))
    ((core-wf-rec-p term)
     (fconcat
      (ftext "wfRecAcc")
      (repl-doc-delimited
       "(" ")"
       (append (list (repl-core-term-doc (core-wf-rec-evidence term))
                     (repl-core-term-doc (core-wf-rec-step term)))
               (mapcar #'repl-core-term-doc (core-wf-rec-indices term))))))
    (t
     (ftext (format nil "~S" (core-term->s-expression term))))))

(defun repl-format-doc-string (doc)
  (render-fmt-doc doc *format-line-width*))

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
  (let ((*diagnostic-source* source)
        (program nil)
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
  (let ((*diagnostic-source* source))
    (multiple-value-bind (program diagnostics)
        (parse-source-recovering source)
      (if diagnostics
          (values nil diagnostics)
          (values program nil)))))

(defun repl-check-session-program (session program)
  (analyze-program-in-project
   program
   (repl-session-module-name session)
   (or (repl-session-project-root session) (uiop:getcwd))))

(defun repl-print-analysis-diagnostics (result session)
  (let ((diagnostics
          (cond
            ((analysis-result-p result)
             (analysis-result-diagnostics result))
            ((diagnostic-p result)
             (list result))
            (t nil))))
    (when diagnostics
      (call-with-diagnostic-display-context
       (lambda ()
         (dolist (diagnostic diagnostics)
           (repl-print-diagnostic
            diagnostic (repl-session-error-output session)))))
      t)))

(defun repl-analysis-checked-program (result)
  (cond
    ((analysis-result-p result)
     (analysis-result-checked-program result))
    ((diagnostic-p result)
     nil)
    (t result)))

(defun repl-identifier-char-p (character)
  (or (alphanumericp character)
      (char= character #\_)))

(defun repl-definition-like-source-p (source)
  (let ((trimmed (repl-trim source)))
    (or (some (lambda (keyword)
                (and (>= (length trimmed) (length keyword))
                     (string= keyword trimmed
                              :end2 (length keyword))))
              '("import" "export" "impl" "mutual"))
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
        (in-block-comment nil)
        (length (length source))
        (index 0))
    (loop while (< index length)
          do (let ((character (char source index)))
               (cond
                 (in-comment
                  (when (char= character #\NewLine)
                    (setf in-comment nil)))
                 (in-block-comment
                  (when (and (char= character #\*)
                             (< (1+ index) length)
                             (char= (char source (1+ index)) #\/))
                    (setf in-block-comment nil)
                    (incf index)))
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
                 ((and (char= character #\/)
                       (< (1+ index) length)
                       (char= (char source (1+ index)) #\*))
                  (setf in-block-comment t)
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
    (or in-block-comment
        (and (not in-string) (not (null stack))))))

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
      (when (surface-binding-p item)
        (push (surface-binding-name item) names)))
    (nreverse names)))

(defun repl-expression-program (session expression name)
  (let* ((program (repl-ensure-cached-program session))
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

(defun repl-definition-type-value (checked-program id)
  (let* ((definition
           (find id (checked-program-definitions checked-program)
                 :key #'core-definition-id
                 :test #'string=))
         (signature
           (when definition (core-definition-signature definition)))
         (global-env (checked-program-global-env checked-program)))
    (when signature
      (handler-case (eval-core signature nil global-env)
        (error () nil)))))

(defun repl-array-element-type (type)
  (multiple-value-bind (arguments ok)
      (semantic-global-application-arguments type "std:Array")
    (when (and ok (= 2 (length arguments)))
      (second arguments))))

(defun repl-format-typed-record-doc (value record-type depth)
  (let ((fields (core-record-type-fields (sem-record-type-term record-type)))
        (slots (rt-record-slots value))
        (slot-index 0)
        (prior-values nil)
        (entries nil))
    (block format-record
      (loop for field in fields
            for field-index from 0
            do (let* ((field-type
                        (instantiate-record-field-type
                         record-type field-index prior-values))
                      (erased (core-field-erased-p field field-type)))
                 (if erased
                     (setf prior-values
                           (append prior-values
                                   (list
                                    (make-sem-neutral-var
                                     (+ 100000000 field-index)))))
                     (progn
                       (when (>= slot-index (length slots))
                         (return-from format-record
                           (ftext (oracle-format-value value))))
                       (let ((slot-value (nth slot-index slots)))
                         (push
                          (fconcat
                           (ftext (core-field-name field))
                           (ftext " = ")
                           (repl-format-typed-value-doc
                            slot-value field-type (1+ depth)))
                          entries)
                         (incf slot-index)
                         (setf prior-values
                               (append prior-values
                                       (list
                                        (make-sem-neutral-var
                                         (+ 100000000 field-index)))))))))))
    (if (null entries)
        (ftext "{}")
        (repl-doc-delimited "{" "}" (nreverse entries) :inner-space t))))

(defun repl-format-typed-array-doc (value type depth)
  (let ((element-type (repl-array-element-type type)))
    (if element-type
        (repl-doc-delimited
         "[" "]"
         (loop for element across (rt-array-elements value)
               collect (repl-format-typed-value-doc
                        element element-type (1+ depth))))
        (ftext (oracle-format-value value)))))

(defun repl-fin-choice-type-p (type)
  (and (sem-choice-type-p type)
       (or (equal "std:Fin" (sem-choice-type-nominal-id type))
           (equal "std:Fin" (sem-choice-type-source-global-id type)))))

(defun repl-sequence-choice-type-p (type)
  (and (sem-choice-type-p type)
       (member (sem-choice-type-source-global-id type)
               '("std:List" "std:Vect")
               :test #'string=)))

(defun repl-sequence-element-type (type)
  (let ((spec (find "Cons" (sem-choice-constructor-specs type)
                    :key #'core-constructor-spec-name
                    :test #'string=)))
    (when spec
      (first (eval-choice-payload-types type spec)))))

(defun repl-format-typed-constructor-doc (value type depth)
  (let* ((specs (sem-choice-constructor-specs type))
         (unique-id (rt-constructor-unique-id value))
         (name (rt-constructor-name value))
         (spec (or (and unique-id
                        (find unique-id specs
                              :key #'core-constructor-spec-unique-id
                              :test #'equal))
                   (find name specs
                         :key #'core-constructor-spec-name
                         :test #'string=)))
         (slots (rt-constructor-slots value)))
    (if (null spec)
        (ftext (oracle-format-value value))
        (let ((payload-types (eval-choice-payload-types type spec)))
          (if (or (null slots)
                  (not (= (length payload-types) (length slots))))
              (ftext (oracle-format-value value))
              (fconcat
               (ftext name)
               (repl-doc-delimited
                "(" ")"
                (loop for slot in slots
                      for payload-type in payload-types
                      collect (repl-format-typed-value-doc
                               slot payload-type (1+ depth))))))))))

(defun repl-format-typed-value-doc (value type &optional (depth 0))
  (let ((semantic-type
          (and type
               (handler-case (force-semantic-value type)
                 (error () nil)))))
    (if (or (null semantic-type) (> depth 100))
        (ftext (oracle-format-value value))
        (let ((unwrapped
                (handler-case (unwrap-semantic-newtype semantic-type)
                  (error () semantic-type))))
          (cond
            ((rt-nat-p value)
             (ftext (format nil "~D" (rt-nat-value value))))
            ((rt-fin-p value)
             (ftext (format nil "~D" (rt-fin-value value))))
            ((and (rt-constructor-p value)
                  (rt-nat-integer value))
             (ftext (format nil "~D" (rt-nat-integer value))))
            ((and (rt-constructor-p value)
                  (repl-fin-choice-type-p unwrapped)
                  (rt-fin-integer value))
             (ftext (format nil "~D" (rt-fin-integer value))))
            ((and (rt-record-p value) (sem-record-type-p unwrapped))
             (repl-format-typed-record-doc value unwrapped depth))
            ((and (rt-array-p value)
                  (repl-array-element-type unwrapped))
             (repl-format-typed-array-doc value unwrapped depth))
            ((and (rt-constructor-p value)
                  (repl-sequence-choice-type-p unwrapped))
             (multiple-value-bind (elements ok)
                 (rt-list-elements value)
               (if (not ok)
                   (ftext (oracle-format-value value))
                   (if (null elements)
                       (ftext "[]")
                       (let ((element-type
                               (repl-sequence-element-type unwrapped)))
                         (if (null element-type)
                             (ftext (oracle-format-value value))
                             (repl-doc-delimited
                              "[" "]"
                              (loop for element in elements
                                    collect
                                    (repl-format-typed-value-doc
                                     element element-type (1+ depth))))))))))
            ((and (rt-constructor-p value)
                  (sem-choice-type-p unwrapped))
             (repl-format-typed-constructor-doc value unwrapped depth))
            (t
             (ftext (oracle-format-value value))))))))

(defun repl-definition-type-doc (checked-program id module-name)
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
          (repl-core-term-doc type-term))
        (ftext "?"))))

(defun repl-definition-type-string (checked-program id module-name)
  (repl-format-doc-string
   (repl-definition-type-doc checked-program id module-name)))

(defun repl-check-expression (session expression &optional source)
  (let* ((name (format nil "__repl_expr_~D"
                       (incf (repl-session-counter session))))
         (program (repl-expression-program session expression name))
         (result
           (if source
               (let ((*diagnostic-source* source))
                 (repl-check-session-program session program))
               (repl-check-session-program session program))))
    (values result name)))

(defun repl-print-expression-type (session expression &optional source)
  (multiple-value-bind (result name)
      (repl-check-expression session expression source)
    (if (repl-print-analysis-diagnostics result session)
        nil
        (let ((checked (repl-analysis-checked-program result))
              (id (format nil "~A:~A"
                          (repl-session-module-name session) name)))
          (repl-write-line (repl-session-output session)
                           "~A"
                           (repl-definition-type-string
                            checked id (repl-session-module-name session)))))))

(defun repl-evaluate-expression (session expression &optional source)
  (let ((*diagnostic-source* source))
    (multiple-value-bind (result name)
        (repl-check-expression session expression source)
      (if (repl-print-analysis-diagnostics result session)
          nil
          (let* ((checked (repl-analysis-checked-program result))
                 (module-name (repl-session-module-name session))
                 (id (format nil "~A:~A" module-name name))
                 (type-value (repl-definition-type-value checked id))
                 (type-doc
                   (repl-definition-type-doc checked id module-name))
                 (type-string (repl-format-doc-string type-doc)))
            (handler-case
                (let* ((erased-program
                         (erase-program
                          checked
                          :definition-cache
                          (repl-erased-definition-cache session)))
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
                        (repl-write-line
                         (repl-session-output session)
                         "~A"
                         (repl-format-doc-string
                          (fconcat
                           (repl-format-typed-value-doc value type-value)
                           (ftext ": ")
                           type-doc))))))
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
                 (repl-session-error-output session)))))))))

(defun repl-write-typed-result (session value type multiplicity)
  (let* ((type-core (readback-value type 0))
         (type-doc (repl-annotated-type-doc type-core multiplicity)))
    (repl-write-line
     (repl-session-output session)
     "~A"
     (repl-format-doc-string
      (fconcat
       (repl-format-typed-value-doc value type)
       (ftext ": ")
       type-doc)))))

(defun repl-write-run-result
    (session result &key result-type result-multiplicity)
  (cond
    ((diagnostic-p result)
     (repl-print-diagnostic result (repl-session-error-output session)))
    ((rt-handle-p result)
     (if (eq (rt-handle-state result) :done)
         (repl-write-line (repl-session-output session)
                          "exited with code ~D"
                          (or (rt-handle-exit-code result) 0))
         (if result-type
             (repl-write-typed-result
              session result result-type (or result-multiplicity :default))
             (repl-write-line (repl-session-output session)
                              "~A"
                              (oracle-format-value result)))))
    (t
     (if result-type
         (repl-write-typed-result
          session result result-type (or result-multiplicity :default))
         (repl-write-line (repl-session-output session)
                          "~A"
                          (oracle-format-value result))))))

(defun repl-result-type-info (declared-type)
  (cond
    ((null declared-type)
     (values nil nil))
    ((sem-pi-group-p declared-type)
     (let* ((pi-term (sem-pi-group-term declared-type))
            (binders (core-pi-group-binders pi-term)))
       (when (null binders)
         (values (instantiate-pi-result declared-type nil)
                 (core-effective-pi-result-multiplicity pi-term)))))
    (t
     (values declared-type :default))))

(defun repl-project-result-type-info (root)
  (let ((config (handler-case (load-project-config root)
                  (error () nil))))
    (unless (or (null config) (diagnostic-p config))
      (let* ((module-name (or (project-config-main-module config) "main"))
             (entry (or (project-config-entry config)
                        (unless (project-config-manifest-p config) "main")))
             (analysis (analyze-project root :module module-name))
             (checked (analysis-result-checked-program analysis)))
        (when checked
          (multiple-value-bind (declared-type function-term diagnostic)
              (resolve-entry-target checked module-name entry)
            (declare (ignore function-term diagnostic))
            (repl-result-type-info declared-type)))))))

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

(defun repl-with-world-applied-expression-p (expression)
  (or (surface-section-p expression)
      (and (surface-lambda-p expression)
           (= 1 (length (surface-lambda-parameters expression)))
           (null (surface-lambda-implicit-parameters expression))
           (null (surface-lambda-implicit-constraints expression))
           (let ((parameter
                   (first (surface-lambda-parameters expression))))
             (and (null (surface-pattern-parameter-annotation parameter))
                  (surface-variable-pattern-p
                   (surface-pattern-parameter-pattern parameter)))))))

(defun repl-with-world-applied-expression (expression)
  (if (not (repl-with-world-applied-expression-p expression))
      expression
      (let* ((span (surface-span expression))
             (parameter-name "__with_world_world")
             (parameter
               (make-surface-pattern-parameter
                :pattern (make-surface-variable-pattern
                          :name parameter-name :span span)
                :annotation (parse-expression-raw "affine OSWorld(Ready)")
                :span span)))
        (make-surface-lambda
         :implicit-parameters nil
         :implicit-constraints nil
         :parameters (list parameter)
         :result-annotation nil
         :body (make-surface-application
                :function expression
                :arguments (list (make-surface-variable
                                  :name parameter-name :span span))
                :span span)
         :span span))))

(defun repl-run-with-world-expression (session expression &optional source)
  (let ((*diagnostic-source* source)
        (expression (repl-with-world-applied-expression expression)))
    (multiple-value-bind (result name)
        (repl-check-expression session expression source)
      (if (repl-print-analysis-diagnostics result session)
          nil
          (let* ((checked (repl-analysis-checked-program result))
                 (module-name (repl-session-module-name session))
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
                (let* ((erased-program
                         (erase-program
                          checked
                          :definition-cache
                          (repl-erased-definition-cache session)))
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
                               (runtime-make-osworld-handle
                                :ready :token "repl-os-world-0"))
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
                        (if (and (rt-handle-p value)
                                 (eq (rt-handle-state value) :done))
                            (repl-write-run-result session value)
                            (repl-write-typed-result
                             session value
                             (instantiate-pi-result
                              type (list (make-sem-neutral-var 0)))
                             (core-effective-pi-result-multiplicity
                              (sem-pi-group-term type)))))))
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
                 (repl-session-error-output session)))))))))

(defun repl-execute-definition (session source program)
  (let ((old-entries (repl-session-entries session)))
    (setf (repl-session-entries session)
          (append old-entries
                  (list (make-repl-entry :kind :interactive :source source))))
    (multiple-value-bind (full-program parse-diagnostics)
        (repl-parse-program-source (repl-session-source session))
      (if parse-diagnostics
          (progn
            (setf (repl-session-entries session) old-entries)
            (dolist (diagnostic parse-diagnostics)
              (repl-print-diagnostic diagnostic
                                     (repl-session-error-output session))))
          (let* ((full-source (repl-session-source session))
                 (result
                   (let ((*diagnostic-source* full-source))
                     (repl-check-session-program session full-program))))
            (if (repl-print-analysis-diagnostics result session)
                (setf (repl-session-entries session) old-entries)
                (progn
                  (repl-update-program-cache session full-source full-program)
                  (let ((names (repl-defined-names program)))
                    (if names
                        (repl-write-line (repl-session-output session)
                                         "defined ~{~A~^, ~}" names)
                        (repl-write-line (repl-session-output session) "ok"))))))))))

(defun repl-execute-pending (session source)
  (multiple-value-bind (kind parsed diagnostic)
      (repl-parse-source source)
    (cond
      (diagnostic
       (repl-print-diagnostic diagnostic (repl-session-error-output session)))
      ((eq kind :program)
       (when (surface-program-items parsed)
         (repl-execute-definition session source parsed)))
      ((eq kind :expression)
       (repl-evaluate-expression session parsed source)))))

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
    (multiple-value-bind (program parse-diagnostics)
        (repl-parse-program-source (repl-session-source session))
      (if parse-diagnostics
          (dolist (diagnostic parse-diagnostics)
            (repl-print-diagnostic diagnostic
                                   (repl-session-error-output session)))
          (let ((analysis
                  (let ((*diagnostic-source*
                          (repl-session-source session)))
                    (repl-check-session-program session program))))
            (if (repl-print-analysis-diagnostics analysis session)
                nil
                (let* ((checked
                         (repl-analysis-checked-program analysis))
                       (result
                        (run-checked-program checked module-name "main"
                                             :args arguments))
                       (result-type nil)
                       (result-multiplicity nil)
                       (project-fallback-p nil))
                  (when (and (diagnostic-p result)
                             (eq (diagnostic-code result) :entry-not-found)
                             (repl-session-project-root session))
                    (setf result
                          (run-project (repl-session-project-root session)
                                       :args arguments)
                          project-fallback-p t))
                  (when (not (diagnostic-p result))
                    (if project-fallback-p
                        (multiple-value-setq (result-type result-multiplicity)
                          (repl-project-result-type-info
                           (repl-session-project-root session)))
                        (multiple-value-bind
                              (declared-type function-term diagnostic)
                            (resolve-entry-target checked module-name "main")
                          (declare (ignore function-term diagnostic))
                          (multiple-value-setq (result-type result-multiplicity)
                            (repl-result-type-info declared-type)))))
                  (repl-write-run-result
                   session result
                   :result-type result-type
                   :result-multiplicity result-multiplicity))))))))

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
          (multiple-value-bind (full-program parse-diagnostics)
              (repl-parse-program-source (repl-session-source session))
            (if parse-diagnostics
                (progn
                  (setf (repl-session-entries session) old-entries)
                  (dolist (diagnostic parse-diagnostics)
                    (repl-print-diagnostic
                     diagnostic (repl-session-error-output session))))
                (let* ((full-source (repl-session-source session))
                       (result
                         (let ((*diagnostic-source* full-source))
                           (repl-check-session-program session full-program))))
                  (if (repl-print-analysis-diagnostics result session)
                      (setf (repl-session-entries session) old-entries)
                      (progn
                        (repl-update-program-cache
                         session full-source full-program)
                        (repl-write-line (repl-session-output session)
                                         "loaded ~A" path)))))))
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
          (multiple-value-bind (full-program parse-diagnostics)
              (repl-parse-program-source (repl-session-source session))
            (if parse-diagnostics
                (progn
                  (setf (repl-session-entries session) old-entries)
                  (dolist (diagnostic parse-diagnostics)
                    (repl-print-diagnostic
                     diagnostic (repl-session-error-output session))))
                (let* ((full-source (repl-session-source session))
                       (result
                         (let ((*diagnostic-source* full-source))
                           (repl-check-session-program session full-program))))
                  (if (repl-print-analysis-diagnostics result session)
                      (setf (repl-session-entries session) old-entries)
                      (progn
                        (repl-update-program-cache
                         session full-source full-program)
                        (repl-write-line (repl-session-output session)
                                         "reloaded"))))))))))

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
  (let* ((stream (repl-session-output session))
         (entries
           '((":help, :h" . "show this help")
             (":type <expr>" . "show inferred type")
             (":load <path>" . "load a source file into the session")
             (":reload" . "reload loaded files")
             (":run [args...]" . "run session main (or project main)")
             (":with-world <expr>" . "run expression with a fresh OSWorld(Ready)")
             (":reset" . "clear session definitions")
             (":paste" . "paste multi-line input, finish with .")
             (":quit, :exit, :q" . "exit the REPL")
             ("Enter" . "submit input (continues when incomplete)")
             ("Shift+Enter / Ctrl-J" . "insert a new line without submitting")))
         (width (+ 2 (reduce #'max entries
                             :key (lambda (entry) (length (car entry)))))))
    (dolist (entry entries)
      (let ((command (car entry))
            (description (cdr entry)))
        (repl-write-line stream "~A~A~A"
                         command
                         (make-string (- width (length command))
                                      :initial-element #\Space)
                         description)))))

(defun repl-handle-command (session command argument)
  (cond
    ((member command '(":quit" ":exit" ":q") :test #'string=)
     (values t t))
    ((member command '(":help" ":h") :test #'string=)
     (repl-help session)
     (values t nil))
    ((string= command ":type")
     (if (zerop (length argument))
         (repl-write-line (repl-session-error-output session)
                          ":type requires an expression")
         (let ((*diagnostic-source* argument)
               (parsed nil)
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
               (repl-print-expression-type session parsed argument))))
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
     (repl-invalidate-cache session)
     (repl-write-line (repl-session-output session) "reset")
     (values t nil))
    ((string= command ":run")
     (repl-run-session session (repl-split-words argument))
     (values t nil))
    ((string= command ":with-world")
     (let* ((expression-source
              (if (zerop (length argument)) "main" argument))
            (*diagnostic-source* expression-source)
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
           (repl-run-with-world-expression session parsed expression-source)))
     (values t nil))
    ((string= command ":paste")
     (values t nil :paste))
    (t
     (repl-write-line (repl-session-error-output session)
                      "unknown command ~A; use :help" command)
     (values t nil))))

(defstruct repl-history
  (entries (make-array 0 :adjustable t :fill-pointer 0)))

(defun repl-history-add (history entry)
  (when (and (stringp entry) (plusp (length entry)))
    (vector-push-extend entry (repl-history-entries history)))
  entry)

(defun repl-history-count (history)
  (length (repl-history-entries history)))

(defun repl-history-ref (history index)
  (aref (repl-history-entries history) index))

(defstruct repl-editor
  (lines (list ""))
  (row 0)
  (col 0)
  (history-index nil)
  (draft nil)
  (paste-p nil)
  (rendered-row nil))

(defun repl-editor-line (editor)
  (nth (repl-editor-row editor) (repl-editor-lines editor)))

(defun repl-editor-set-line (editor line)
  (setf (nth (repl-editor-row editor) (repl-editor-lines editor)) line))

(defun repl-editor-line-count (editor)
  (length (repl-editor-lines editor)))

(defun repl-editor-last-row (editor)
  (1- (repl-editor-line-count editor)))

(defun repl-source-of-lines (lines)
  (with-output-to-string (stream)
    (loop for line in lines
          for first = t then nil
          do (unless first
               (write-char #\Newline stream))
             (write-string line stream))))

(defun repl-editor-source (editor)
  (repl-source-of-lines (repl-editor-lines editor)))

(defun repl-editor-replace-lines (editor lines)
  (setf (repl-editor-lines editor) lines
        (repl-editor-row editor) (1- (length lines))
        (repl-editor-col editor) (length (car (last lines)))))

(defun repl-editor-trim-trailing-empty-lines (lines)
  (let ((result (reverse lines)))
    (loop while (and (rest result)
                     (zerop (length (repl-trim (first result)))))
          do (pop result))
    (nreverse result)))

(defun repl-history-lines (entry)
  (let ((lines nil)
        (start 0))
    (loop for index from 0 below (length entry)
          when (char= (char entry index) #\Newline)
            do (push (subseq entry start index) lines)
               (setf start (1+ index)))
    (push (subseq entry start) lines)
    (nreverse lines)))

(defun repl-editor-reset (editor)
  (setf (repl-editor-lines editor) (list "")
        (repl-editor-row editor) 0
        (repl-editor-col editor) 0
        (repl-editor-history-index editor) nil
        (repl-editor-draft editor) nil))

(defun repl-editor-insert-char (editor character)
  (let* ((line (repl-editor-line editor))
         (col (repl-editor-col editor))
         (updated
           (concatenate 'string
                        (subseq line 0 col)
                        (string character)
                        (subseq line col))))
    (repl-editor-set-line editor updated)
    (incf (repl-editor-col editor))))

(defun repl-editor-backspace (editor)
  (let ((row (repl-editor-row editor))
        (col (repl-editor-col editor)))
    (cond
      ((> col 0)
       (let* ((line (repl-editor-line editor))
              (updated
                (concatenate 'string
                             (subseq line 0 (1- col))
                             (subseq line col))))
         (repl-editor-set-line editor updated)
         (decf (repl-editor-col editor))))
      ((> row 0)
       (let* ((lines (repl-editor-lines editor))
              (previous (nth (1- row) lines))
              (current (nth row lines))
              (updated-lines
                (append (subseq lines 0 (1- row))
                        (list (concatenate 'string previous current))
                        (subseq lines (1+ row)))))
         (setf (repl-editor-lines editor) updated-lines
               (repl-editor-row editor) (1- row)
               (repl-editor-col editor) (length previous)))))))

(defun repl-editor-delete (editor)
  (let ((row (repl-editor-row editor))
        (col (repl-editor-col editor))
        (line (repl-editor-line editor)))
    (cond
      ((< col (length line))
       (repl-editor-set-line
        editor
        (concatenate 'string
                     (subseq line 0 col)
                     (subseq line (1+ col)))))
      ((< row (repl-editor-last-row editor))
       (let* ((lines (repl-editor-lines editor))
              (next (nth (1+ row) lines))
              (updated-lines
                (append (subseq lines 0 row)
                        (list (concatenate 'string line next))
                        (subseq lines (+ row 2)))))
         (setf (repl-editor-lines editor) updated-lines))))))

(defun repl-editor-insert-newline (editor)
  (let* ((line (repl-editor-line editor))
         (col (repl-editor-col editor))
         (before (subseq line 0 col))
         (after (subseq line col))
         (lines (repl-editor-lines editor))
         (row (repl-editor-row editor))
         (updated-lines
           (append (subseq lines 0 row)
                   (list before after)
                   (subseq lines (1+ row)))))
    (setf (repl-editor-lines editor) updated-lines
          (repl-editor-row editor) (1+ row)
          (repl-editor-col editor) 0)))

(defun repl-editor-clear-line (editor)
  (repl-editor-set-line editor "")
  (setf (repl-editor-col editor) 0))

(defun repl-editor-move-left (editor)
  (when (> (repl-editor-col editor) 0)
    (decf (repl-editor-col editor))))

(defun repl-editor-move-right (editor)
  (when (< (repl-editor-col editor) (length (repl-editor-line editor)))
    (incf (repl-editor-col editor))))

(defun repl-editor-home (editor)
  (setf (repl-editor-col editor) 0))

(defun repl-editor-end (editor)
  (setf (repl-editor-col editor) (length (repl-editor-line editor))))

(defun repl-editor-load-history (editor history index)
  (let* ((entry (repl-history-ref history index))
         (lines (repl-history-lines entry)))
    (setf (repl-editor-history-index editor) index
          (repl-editor-lines editor) lines
          (repl-editor-row editor) (1- (length lines))
          (repl-editor-col editor) (length (car (last lines))))))

(defun repl-editor-history-up (editor history)
  (let ((row (repl-editor-row editor)))
    (if (> row 0)
        (progn
          (setf (repl-editor-row editor) (1- row))
          (setf (repl-editor-col editor)
                (min (repl-editor-col editor)
                     (length (repl-editor-line editor)))))
        (let ((count (repl-history-count history))
              (index (repl-editor-history-index editor)))
          (cond
            ((zerop count) nil)
            ((null index)
             (setf (repl-editor-draft editor)
                   (list (copy-list (repl-editor-lines editor))
                         (repl-editor-row editor)
                         (repl-editor-col editor)))
             (repl-editor-load-history editor history (1- count)))
            ((> index 0)
             (repl-editor-load-history editor history (1- index)))
            (t nil))))))

(defun repl-editor-history-down (editor history)
  (let ((row (repl-editor-row editor))
        (last-row (repl-editor-last-row editor)))
    (if (< row last-row)
        (progn
          (setf (repl-editor-row editor) (1+ row))
          (setf (repl-editor-col editor)
                (min (repl-editor-col editor)
                     (length (repl-editor-line editor)))))
        (let ((index (repl-editor-history-index editor)))
          (when index
            (let ((count (repl-history-count history)))
              (if (< (1+ index) count)
                  (repl-editor-load-history editor history (1+ index))
                  (let ((draft (repl-editor-draft editor)))
                    (setf (repl-editor-history-index editor) nil
                          (repl-editor-draft editor) nil)
                    (if draft
                        (setf (repl-editor-lines editor) (first draft)
                              (repl-editor-row editor) (second draft)
                              (repl-editor-col editor) (third draft))
                        (setf (repl-editor-lines editor) (list "")
                              (repl-editor-row editor) 0
                              (repl-editor-col editor) 0))))))))))

(defun repl-write-ansi (stream control &rest arguments)
  (write-char (code-char 27) stream)
  (write-char #\[ stream)
  (apply #'format stream control arguments))

(defun repl-char-display-width (character)
  (let ((code (char-code character)))
    (cond
      ;; Control chars and common zero-width combining/format chars
      ((or (< code #x20)
           (<= #x7F code #x9F)
           (<= #x0300 code #x036F)
           (<= #x1AB0 code #x1AFF)
           (<= #x1DC0 code #x1DFF)
           (<= #x200B code #x200F)
           (<= #x20D0 code #x20FF)
           (<= #xFE00 code #xFE0F)
           (<= #xFE20 code #xFE2F)
           (= code #xFEFF))
       0)
      ;; East Asian Wide / Fullwidth and common wide emoji ranges
      ((or (<= #x1100 code #x115F)
           (<= #x2329 code #x232A)
           (<= #x2E80 code #x303E)
           (<= #x3040 code #xA4CF)
           (<= #xAC00 code #xD7A3)
           (<= #xF900 code #xFAFF)
           (<= #xFE10 code #xFE19)
           (<= #xFE30 code #xFE6F)
           (<= #xFF00 code #xFF60)
           (<= #xFFE0 code #xFFE6)
           (<= #x1F300 code #x1FAFF)
           (<= #x20000 code #x2FFFD)
           (<= #x30000 code #x3FFFD))
       2)
      (t 1))))

(defun repl-string-display-width (string &key (start 0) (end (length string)))
  (let ((width 0)
        (limit (min end (length string))))
    (loop for index from start below limit
          do (incf width (repl-char-display-width (char string index))))
    width))

(defun repl-editor-render (editor output interactive-p prompt-p)
  (when interactive-p
    (let* ((lines (repl-editor-lines editor))
           (old-row (repl-editor-rendered-row editor))
           (row (repl-editor-row editor))
           (col (repl-editor-col editor))
           (current-line (nth row lines))
           (last-row (1- (length lines)))
           (primary (if (not prompt-p)
                        ""
                        (if (repl-editor-paste-p editor)
                            "...     "
                            "castam> ")))
           (continuation (if prompt-p "...     " ""))
           (prompt-for-row (if (zerop row) primary continuation))
           (column (+ (repl-string-display-width prompt-for-row)
                      (repl-string-display-width
                       current-line :end (min col (length current-line))))))
      (when old-row
        (when (> old-row 0)
          (repl-write-ansi output "~DA" old-row)))
      (write-char #\Return output)
      (repl-write-ansi output "J")
      (loop for line in lines
            for index from 0
            do (write-string (if (zerop index) primary continuation) output)
               (write-string line output)
               (when (< index last-row)
                 (write-char #\Newline output)))
      (when (< row last-row)
        (repl-write-ansi output "~DA" (- last-row row)))
      (write-char #\Return output)
      (when (> column 0)
        (repl-write-ansi output "~DC" column))
      (setf (repl-editor-rendered-row editor) row)
      (finish-output output))))

(defun repl-editor-finish-render (editor output interactive-p)
  (when interactive-p
    (let* ((row (repl-editor-row editor))
           (last-row (repl-editor-last-row editor))
           (delta (- last-row row)))
      (when (> delta 0)
        (repl-write-ansi output "~DB" delta))
      (write-char #\Return output)
      (write-char #\Newline output)
      (finish-output output)
      (setf (repl-editor-rendered-row editor) nil))))

(defun repl-unwrap-stream (stream direction)
  #+sbcl
  (loop
    (cond
      ((typep stream 'sb-sys:fd-stream)
       (return stream))
      ((typep stream 'synonym-stream)
       (setf stream (symbol-value (synonym-stream-symbol stream))))
      ((typep stream 'two-way-stream)
       (setf stream (ecase direction
                      (:input (two-way-stream-input-stream stream))
                      (:output (two-way-stream-output-stream stream)))))
      ((typep stream 'echo-stream)
       (setf stream (ecase direction
                      (:input (echo-stream-input-stream stream))
                      (:output (echo-stream-output-stream stream)))))
      (t (return nil))))
  #-sbcl nil)

(defun repl-stream-fd (stream &optional (direction :input))
  #+sbcl
  (let ((unwrapped (repl-unwrap-stream stream direction)))
    (and unwrapped (sb-sys:fd-stream-fd unwrapped)))
  #-sbcl nil)

(defun repl-tty-stream-p (stream &optional (direction :input))
  #+sbcl
  (let ((fd (repl-stream-fd stream direction)))
    (and fd (plusp (sb-unix:unix-isatty fd))))
  #-sbcl nil)

(defmacro with-repl-raw-input ((stream interactive-p) &body body)
  (let ((fd (gensym "FD"))
        (original (gensym "ORIGINAL"))
        (raw (gensym "RAW")))
    `(let ((,fd (and ,interactive-p (repl-stream-fd ,stream :input))))
       (if (null ,fd)
           (progn ,@body)
           (let ((,original (sb-posix:tcgetattr ,fd)))
             (unwind-protect
                  (let ((,raw (sb-posix:tcgetattr ,fd)))
                    (setf (sb-posix:termios-lflag ,raw)
                          (logandc2 (sb-posix:termios-lflag ,raw)
                                    (logior sb-posix:icanon
                                            sb-posix:echo
                                            sb-posix:isig)))
                    (setf (sb-posix:termios-iflag ,raw)
                          (logandc2 (sb-posix:termios-iflag ,raw)
                                    sb-posix:icrnl))
                    (sb-posix:tcsetattr ,fd sb-posix:tcsanow ,raw)
                    ,@body)
               (sb-posix:tcsetattr ,fd sb-posix:tcsanow ,original)))))))

(defun repl-parameter-parts (string)
  (let ((parts nil)
        (start 0))
    (loop for index from 0 below (length string)
          when (char= (char string index) #\;)
            do (push (subseq string start index) parts)
               (setf start (1+ index)))
    (push (subseq string start) parts)
    (nreverse parts)))

(defun repl-csi-key (parameter-string final)
  (let ((parts (repl-parameter-parts parameter-string)))
    (cond
      ((char= final #\A) :up)
      ((char= final #\B) :down)
      ((char= final #\C) :right)
      ((char= final #\D) :left)
      ((char= final #\H) :home)
      ((char= final #\F) :end)
      ((char= final #\u)
       (cond
         ((and (>= (length parts) 1)
               (string= (first parts) "13"))
          (if (and (>= (length parts) 2)
                   (member (second parts) '("2" "3") :test #'string=))
              :newline
              :enter))
         (t :ignore)))
      ((char= final #\~)
       (cond
         ((and (= (length parts) 3)
               (string= (first parts) "27")
               (member (second parts) '("2" "3") :test #'string=)
               (string= (third parts) "13"))
          :newline)
         ((and (= (length parts) 2)
               (string= (first parts) "13")
               (member (second parts) '("2" "3") :test #'string=))
          :newline)
         ((string= parameter-string "3") :delete)
         ((member parameter-string '("1" "7") :test #'string=) :home)
         ((member parameter-string '("4" "8") :test #'string=) :end)
         (t :ignore)))
      (t :ignore))))

(defun repl-read-escape-key (input)
  (let ((next (read-char input nil nil)))
    (cond
      ((null next) :ignore)
      ((or (char= next #\Return) (char= next #\Newline)) :newline)
      ((or (char= next #\[) (char= next #\O))
       (let ((params (make-string-output-stream))
             (final nil))
         (loop
           (let ((character (read-char input nil nil)))
             (when (null character)
               (return))
             (if (or (char<= #\0 character #\9)
                     (char= character #\;))
                 (write-char character params)
                 (progn
                   (setf final character)
                   (return)))))
         (repl-csi-key (get-output-stream-string params) final)))
      (t (list :char next)))))

(defun repl-read-editor-key (input interactive-p)
  (let ((character (read-char input nil nil)))
    (cond
      ((null character) :eof)
      ((char= character #\Return) :enter)
      ((char= character #\Newline)
       (if interactive-p :newline :enter))
      ((or (char= character #\Backspace) (char= character #\Rubout)) :backspace)
      ((char= character #\Escape) (repl-read-escape-key input))
      ((< (char-code character) 32)
       (case (char-code character)
         (1 :home)
         (2 :left)
         (3 :cancel)
         (4 :ctrl-d)
         (5 :end)
         (6 :right)
         (12 :redraw)
         (14 :down)
         (16 :up)
         (21 :clear-line)
         (otherwise (list :char character))))
      (t (list :char character)))))

(defun repl-editor-handle-enter (editor)
  (let* ((lines (repl-editor-lines editor))
         (row (repl-editor-row editor))
         (last-row (1- (length lines))))
    (if (repl-editor-paste-p editor)
        (if (and (= row last-row)
                 (string= (repl-trim (repl-editor-line editor)) "."))
            (let ((remaining (subseq lines 0 last-row)))
              (values
               t
               (repl-source-of-lines remaining)
               :paste-submitted))
            (progn
              (repl-editor-insert-newline editor)
              (values nil nil nil)))
        (cond
          ((< row last-row)
           (repl-editor-insert-newline editor)
           (values nil nil nil))
          (t
           (let* ((trimmed-lines
                    (if (zerop (length (repl-trim (repl-editor-line editor))))
                        (repl-editor-trim-trailing-empty-lines lines)
                        lines))
                  (trimmed-p (> (length lines) (length trimmed-lines)))
                  (source (repl-source-of-lines trimmed-lines)))
             (cond
               ((zerop (length (repl-trim source)))
                (when trimmed-p
                  (repl-editor-replace-lines editor trimmed-lines))
                (values t "" :submitted))
               ((and (= (length trimmed-lines) 1)
                     (repl-command-line-p source))
                (when trimmed-p
                  (repl-editor-replace-lines editor trimmed-lines))
                (values t source :submitted))
               ((repl-source-incomplete-p source)
                (if trimmed-p
                    (values t nil :cancelled)
                    (progn
                      (repl-editor-insert-newline editor)
                      (values nil nil nil))))
               (t
                (when trimmed-p
                  (repl-editor-replace-lines editor trimmed-lines))
                (values t source :submitted)))))))))

(defun repl-editor-read
    (session input output &key prompt-p interactive-p paste-p)
  (let* ((history (repl-session-history session))
         (editor (make-repl-editor :paste-p paste-p)))
    (when (and prompt-p (not interactive-p))
      (write-string (if paste-p "...     " "castam> ") output)
      (finish-output output))
    (loop
      (repl-editor-render editor output interactive-p prompt-p)
      (let ((key (repl-read-editor-key input interactive-p)))
        (cond
          ((eq key :eof)
           (let ((source (repl-editor-source editor)))
             (repl-editor-finish-render editor output interactive-p)
             (if (zerop (length (repl-trim source)))
                 (return-from repl-editor-read (values nil :eof))
                 (return-from repl-editor-read
                   (values source :eof-content)))))
          ((eq key :cancel)
           (repl-editor-reset editor)
           (repl-editor-finish-render editor output interactive-p)
           (return-from repl-editor-read (values nil :cancelled)))
          ((eq key :enter)
           (multiple-value-bind (done source status)
               (repl-editor-handle-enter editor)
             (if done
                 (progn
                   (when (and (stringp source)
                              (plusp (length source))
                              (member status
                                      '(:submitted :paste-submitted)
                                      :test #'eq))
                     (repl-history-add history source))
                   (repl-editor-finish-render editor output interactive-p)
                   (return-from repl-editor-read
                     (values source status)))
                 (when (and prompt-p (not interactive-p))
                   (write-string "...     " output)
                   (finish-output output)))))
          ((eq key :up)
           (repl-editor-history-up editor history))
          ((eq key :down)
           (repl-editor-history-down editor history))
          ((eq key :newline)
           (repl-editor-insert-newline editor)
           (when (and prompt-p (not interactive-p))
             (write-string "...     " output)
             (finish-output output)))
          ((eq key :left)
           (repl-editor-move-left editor))
          ((eq key :right)
           (repl-editor-move-right editor))
          ((eq key :home)
           (repl-editor-home editor))
          ((eq key :end)
           (repl-editor-end editor))
          ((eq key :backspace)
           (repl-editor-backspace editor))
          ((eq key :delete)
           (repl-editor-delete editor))
          ((eq key :clear-line)
           (repl-editor-clear-line editor))
          ((eq key :redraw)
           nil)
          ((eq key :ctrl-d)
           (let ((line (repl-editor-line editor))
                 (row (repl-editor-row editor)))
             (if (and (zerop (length line))
                      (zerop row)
                      (= (repl-editor-line-count editor) 1))
                 (progn
                   (repl-editor-finish-render editor output interactive-p)
                   (return-from repl-editor-read (values nil :eof)))
                 (repl-editor-delete editor))))
          ((and (consp key) (eq (first key) :char))
           (repl-editor-insert-char editor (second key)))
          (t nil))))))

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
                  :counter 0
                  :history (make-repl-history)))
        (interactive-p (and prompt-p
                            (repl-tty-stream-p input :input)
                            (repl-tty-stream-p output :output))))
    (block repl-loop
      (let ((paste-p nil))
        (loop
          (multiple-value-bind (source status)
              (with-repl-raw-input (input interactive-p)
                (repl-editor-read session input output
                                  :prompt-p prompt-p
                                  :interactive-p interactive-p
                                  :paste-p paste-p))
            (case status
              (:eof
               (return-from repl-loop 0))
              (:eof-content
               (when (and source (plusp (length (repl-trim source))))
                 (repl-execute-pending
                  session
                  (concatenate 'string source (string #\Newline))))
               (return-from repl-loop 0))
              (:cancelled
               (repl-write-line error-output "input cancelled")
               (setf paste-p nil))
              (:paste-submitted
               (when (and source (plusp (length (repl-trim source))))
                 (repl-execute-pending
                  session
                  (concatenate 'string source (string #\Newline))))
               (setf paste-p nil))
              (:submitted
               (cond
                 ((zerop (length (repl-trim source))) nil)
                 ((and (not (find #\Newline source))
                       (repl-command-line-p source))
                  (multiple-value-bind (command argument)
                      (repl-parse-command source)
                    (multiple-value-bind (handled stop paste)
                        (repl-handle-command session command argument)
                      (declare (ignore handled))
                      (setf paste-p (not (null paste)))
                      (when stop
                        (return-from repl-loop 0)))))
                 (t
                  (repl-execute-pending
                   session
                   (concatenate 'string source (string #\Newline)))))))))))))
