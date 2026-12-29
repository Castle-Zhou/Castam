(in-package #:castam)

(defparameter *erased-export-schema-version* 1)

(defun export-erased-global-repr (id)
  (let ((numeric (find id *builtin-numeric-types*
                       :key (lambda (entry) (getf entry :id))
                       :test #'string=)))
    (cond
      (numeric
       (let ((kind (getf numeric :kind))
             (bits (getf numeric :bits))
             (signed (getf numeric :signed)))
         (cond
           ((and (eq kind :integer) (null bits)) :int)
           ((and (eq kind :integer) signed)
            (intern (format nil "INT~D" bits) :keyword))
           ((eq kind :integer)
            (intern (format nil "UINT~D" bits) :keyword))
           ((eq kind :float)
            (intern (format nil "FLOAT~D" bits) :keyword))
           (t :scalar))))
      ((string= id "std:Bool") :bool)
      ((string= id "std:Char") :char)
      ((string= id "std:String") :string)
      ((string= id "std:Unit") :unit)
      ((string= id "std:Nat") :nat)
      ((string= id "std:Fin") :fin)
      ((string= id "std:Array") :array)
      ((string= id "std:MutArray") :mut-array)
      (t (list :ref id)))))

(defun export-erased-term-repr (term)
  (cond
    ((null term) :unknown)
    ((core-global-p term)
     (export-erased-global-repr (core-global-id term)))
    ((core-app-group-p term)
     (let ((fn (core-app-group-function term)))
       (cond
         ((and (core-global-p fn) (string= (core-global-id fn) "std:Fin"))
          :fin)
         ((and (core-global-p fn) (string= (core-global-id fn) "std:Array"))
          :array)
         ((and (core-global-p fn) (string= (core-global-id fn) "std:MutArray"))
          :mut-array)
         ((core-global-p fn)
          (list :ref (core-global-id fn)))
         (t :unknown))))
    ((core-pi-group-p term) :fn)
    ((core-universe-p term) :erased)
    ((core-record-type-p term) :record)
    ((core-choice-p term) :choice)
    ((core-newtype-p term) :newtype)
    ((core-equal-application-p term) :erased)
    ((core-acc-p term) :erased)
    ((core-multiplicity-p term)
     (export-erased-term-repr (core-multiplicity-type term)))
    ((core-var-p term) :poly)
    (t :unknown)))

(defun export-erased-signature-hint (signature)
  (let ((params nil)
        (current signature))
    (loop while (core-pi-group-p current)
          do (dolist (binder (core-pi-group-binders current))
               (push (list :param
                           (or (core-binder-name binder) nil)
                           (or (core-binder-multiplicity binder) :default)
                           (export-erased-term-repr (core-binder-type binder)))
                     params))
             (setf current (core-pi-group-result current)))
    (list :sig-hint
          (cons :params (nreverse params))
          (list :result (export-erased-term-repr current)))))

(defun export-erased-nat-choice-p (id choice)
  (or (and (stringp id) (string= id "std:Nat"))
      (let* ((ctors (core-choice-constructors choice))
             (names (mapcar #'core-constructor-spec-name ctors)))
        (and (= (length ctors) 2)
             (equal names '("Z" "S"))))))

(defun export-erased-fin-choice-p (id choice)
  (or (and (stringp id) (string= id "std:Fin"))
      (let* ((ctors (core-choice-constructors choice))
             (names (mapcar #'core-constructor-spec-name ctors)))
        (and (= (length ctors) 2)
             (equal names '("FZ" "FS"))))))

(defun export-erased-constructor-layout (spec index total-ctors)
  (let* ((payload-types (core-constructor-spec-payload-types spec))
         (payload-mults (core-constructor-spec-payload-multiplicities spec))
         (unique-id (core-constructor-spec-unique-id spec))
         (tag (cond
                (unique-id unique-id)
                ((= total-ctors 1) nil)
                (t index)))
         (payloads
           (loop for ptype in payload-types
                 for pindex from 0
                 for pmult = (or (and payload-mults
                                      (nth pindex payload-mults))
                                 :default)
                 collect (list :slot pindex pmult
                               (export-erased-term-repr ptype)))))
    (list :ctor-layout
          tag
          (core-constructor-spec-name spec)
          unique-id
          payloads)))

(defun export-erased-definition-layout (definition)
  (let* ((id (core-definition-id definition))
         (body (and (core-definition-body definition)
                    (core-leading-lambda-body
                     (core-definition-body definition)))))
    (cond
      ((and (stringp id) (string= id "std:Fin"))
       (list :choice-layout
             "std:Fin"
             :fin
             (list (list :ctor-layout
                         "std:Fin:ctor:FZ" "FZ" "std:Fin:ctor:FZ" nil)
                   (list :ctor-layout
                         "std:Fin:ctor:FS" "FS" "std:Fin:ctor:FS"
                         (list (list :slot 0 :default :fin))))))
      ((and body (core-choice-p body))
       (let* ((ctors (core-choice-constructors body))
              (total (length ctors))
              (prim-kind (cond
                           ((export-erased-nat-choice-p id body) :nat)
                           ((export-erased-fin-choice-p id body) :fin)
                           (t :choice))))
         (list :choice-layout
               id
               prim-kind
               (loop for spec in ctors
                     for index from 0
                     collect (export-erased-constructor-layout
                              spec index total)))))
      ((and body (core-newtype-p body))
       (list :newtype-layout
             id
             (export-erased-term-repr (core-newtype-underlying body))))
      ((and body (core-record-type-p body))
       (list :record-layout
             id
             (loop for field in (core-record-type-fields body)
                   for slot from 0
                   collect (list :field-layout
                                 slot
                                 (core-field-name field)
                                 (or (core-field-multiplicity field) :default)
                                 (export-erased-term-repr
                                  (core-field-type field))))))
      (t nil))))

(defun export-erased-builtin-layouts ()
  (loop for entry in *builtin-numeric-types*
        collect (list :scalar-layout
                      (getf entry :id)
                      (getf entry :kind)
                      (getf entry :bits)
                      (and (getf entry :signed) t)
                      (getf entry :ffi-descriptor))))

(defun export-erased-collect-layouts (checked-program)
  (let ((layouts (nreverse (export-erased-builtin-layouts)))
        (seen (make-hash-table :test #'equal))
        (global-env (checked-program-global-env checked-program)))
    (dolist (prim-id '("std:Nat" "std:Fin"))
      (let ((def (lookup-core-definition global-env prim-id)))
        (when (and def (not (gethash prim-id seen)))
          (let ((layout (export-erased-definition-layout def)))
            (when layout
              (setf (gethash prim-id seen) t)
              (push layout layouts))))))
    (dolist (definition (checked-program-definitions checked-program))
      (let ((id (core-definition-id definition)))
        (unless (gethash id seen)
          (let ((layout (export-erased-definition-layout definition)))
            (when layout
              (setf (gethash id seen) t)
              (push layout layouts))))))
    (nreverse layouts)))

(defun export-erased-oracle-id (entry)
  (cond
    ((stringp entry) entry)
    ((and (consp entry) (stringp (car entry))) (car entry))
    ((and (consp entry) (getf entry :id)) (getf entry :id))
    (t (princ-to-string entry))))

(defun export-erased-collect-oracles (erased-program)
  (let ((ops castam-primitive-runtime:*primitive-runtime-ops*)
        (seen (make-hash-table :test #'equal))
        (result nil))
    (dolist (entry (erased-program-oracles erased-program))
      (let ((id (export-erased-oracle-id entry)))
        (unless (gethash id seen)
          (setf (gethash id seen) t)
          (let ((op (and (listp ops)
                         (find id ops
                               :key #'castam-primitive-runtime:primitive-op-id
                               :test #'string=))))
            (push (list :oracle
                        id
                        (when op
                          (castam-primitive-runtime:primitive-op-arity op))
                        (when op
                          (castam-primitive-runtime:primitive-op-semantics-domain op)))
                  result)))))
    (nreverse result)))

(defun export-erased-literal-value->sexpr (value)
  (cond
    ((floatp value)
     (list :float-val (double-float->uint64-bits value)))
    ((eq value t)
     (list :scalar t))
    ((null value)
     (list :scalar nil))
    (t
     (list :scalar value))))

(defun erased-term->sexpr (term)
  (etypecase term
    (erased-var
     (list :var (erased-var-index term)))
    (erased-global
     (list :global (erased-global-id term)))
    (erased-literal
     (list :literal
           (erased-literal-kind term)
           (export-erased-literal-value->sexpr (erased-literal-value term))))
    (erased-lam
     (list :lam
           (erased-lam-name term)
           (erased-lam-params term)
           (and (erased-lam-wf-step-p term) t)
           (and (erased-lam-implicit-wrapper-p term) t)
           (erased-term->sexpr (erased-lam-body term))))
    (erased-app
     (list :app
           (erased-term->sexpr (erased-app-function term))
           (mapcar #'erased-term->sexpr (erased-app-arguments term))))
    (erased-record-value
     (list :record
           (mapcar #'erased-term->sexpr (erased-record-value-entries term))))
    (erased-projection
     (list :proj
           (erased-term->sexpr (erased-projection-object term))
           (erased-projection-slot term)
           (erased-projection-key term)))
    (erased-let
     (list :let
           (erased-let-binder term)
           (and (erased-let-release-p term) t)
           (erased-term->sexpr (erased-let-value term))
           (erased-term->sexpr (erased-let-body term))))
    (erased-release
     (list :release
           (erased-release-index term)
           (erased-term->sexpr (erased-release-body term))))
    (erased-constructor
     (list :ctor
           (erased-constructor-tag term)
           (erased-constructor-name term)
           (erased-constructor-unique-id term)
           (mapcar #'erased-term->sexpr (erased-constructor-arguments term))))
    (erased-case
     (list :case
           (erased-term->sexpr (erased-case-scrutinee term))
           (mapcar (lambda (alt)
                     (list :alt
                           (erased-case-alternative-tag alt)
                           (erased-case-alternative-constructor-name alt)
                           (erased-case-alternative-constructor-unique-id alt)
                           (erased-case-alternative-binders alt)
                           (erased-term->sexpr
                            (erased-case-alternative-body alt))))
                   (erased-case-alternatives term))))
    (erased-rec-group
     (list :rec-group
           (mapcar (lambda (entry)
                     (list :rec-entry
                           (erased-rec-entry-name entry)
                           (erased-term->sexpr (erased-rec-entry-body entry))))
                   (erased-rec-group-entries term))))
    (erased-wf-rec
     (list :wf-rec
           (erased-wf-rec-name term)
           (erased-term->sexpr (erased-wf-rec-step term))
           (mapcar #'erased-term->sexpr (erased-wf-rec-indices term))))))

(defun erased-program->sexpr (checked-program &key entry erased-program)
  (let* ((erased (or erased-program (erase-program checked-program)))
         (def-table (make-hash-table :test #'equal)))
    (dolist (def (checked-program-definitions checked-program))
      (setf (gethash (core-definition-id def) def-table) def))
    (list :erased-program
          (list :version *erased-export-schema-version*)
          (list :entry entry)
          (list :oracles (export-erased-collect-oracles erased))
          (list :ffi nil)
          (list :layouts (export-erased-collect-layouts checked-program))
          (list :definitions
                (mapcar (lambda (edef)
                          (let* ((id (erased-definition-id edef))
                                 (cdef (gethash id def-table))
                                 (mult (if cdef
                                           (or (core-definition-value-multiplicity cdef)
                                               :default)
                                           :default))
                                 (sig-hint (if cdef
                                               (export-erased-signature-hint
                                                (core-definition-signature cdef))
                                               (list :sig-hint
                                                     (list :params)
                                                     (list :result :unknown)))))
                            (list :def
                                  id
                                  (list :mult mult)
                                  sig-hint
                                  (erased-term->sexpr
                                   (erased-definition-body edef)))))
                        (erased-program-definitions erased))))))

(defun write-erased-sexpr-string (string stream)
  (write-char #\" stream)
  (loop for ch across string
        do (case ch
             (#\\ (write-string "\\\\" stream))
             (#\" (write-string "\\\"" stream))
             (#\Newline (write-string "\\n" stream))
             (#\Tab (write-string "\\t" stream))
             (#\Return (write-string "\\r" stream))
             (otherwise (write-char ch stream))))
  (write-char #\" stream))

(defun write-erased-sexpr-char (ch stream)
  (case ch
    (#\Space (write-string "#\\Space" stream))
    (#\Newline (write-string "#\\Newline" stream))
    (#\Tab (write-string "#\\Tab" stream))
    (#\Return (write-string "#\\Return" stream))
    (otherwise
     (write-string "#\\" stream)
     (write-char ch stream))))

(defun write-erased-sexpr (sexpr stream)
  (cond
    ((null sexpr)
     (write-string "nil" stream))
    ((eq sexpr t)
     (write-string "t" stream))
    ((keywordp sexpr)
     (write-char #\: stream)
     (write-string (string-downcase (symbol-name sexpr)) stream))
    ((symbolp sexpr)
     (write-string (string-downcase (symbol-name sexpr)) stream))
    ((stringp sexpr)
     (write-erased-sexpr-string sexpr stream))
    ((integerp sexpr)
     (format stream "~D" sexpr))
    ((characterp sexpr)
     (write-erased-sexpr-char sexpr stream))
    ((consp sexpr)
     (write-char #\( stream)
     (loop for cell on sexpr
           for first-p = t then nil
           do (unless first-p
                (write-char #\Space stream))
              (write-erased-sexpr (car cell) stream))
     (write-char #\) stream))
    (t
     (write-erased-sexpr-string (princ-to-string sexpr) stream))))

(defun export-erased-program-to-string (checked-program &key entry erased-program)
  (with-output-to-string (stream)
    (write-erased-sexpr
     (erased-program->sexpr checked-program
                            :entry entry
                            :erased-program erased-program)
     stream)
    (terpri stream)))

(defun export-erased-program-to-file (checked-program path &key entry erased-program)
  (with-open-file (stream path
                          :direction :output
                          :if-exists :supersede
                          :external-format :utf-8)
    (write-erased-sexpr
     (erased-program->sexpr checked-program
                            :entry entry
                            :erased-program erased-program)
     stream)
    (terpri stream)))
