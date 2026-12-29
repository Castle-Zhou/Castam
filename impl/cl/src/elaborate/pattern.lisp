(in-package #:castam)

(defstruct pattern-binding
  name
  type
  core
  (multiplicity :default)
  span)

(defstruct pattern-plan
  bindings
  (irrefutable-p t)
  (refutable-p nil)
  choice-p
  span)

(defun pattern-constructor-at-sign-p (span)
  (let ((source *diagnostic-source*))
    (when (and source
               (span-start-line span)
               (span-start-column span)
               (plusp (span-start-line span))
               (plusp (span-start-column span)))
      (let ((line-start 0))
        (dotimes (i (1- (span-start-line span)))
          (let ((newline (position #\Newline source :start line-start)))
            (if newline
                (setf line-start (1+ newline))
                (return))))
        (let ((index (1- (+ line-start (span-start-column span)))))
          (and (>= index 0)
               (< index (length source))
               (char= (char source index) #\@)))))))

(defun pattern-constructor-name-span (pattern)
  (let ((span (surface-constructor-pattern-span pattern))
        (name (surface-constructor-pattern-name pattern)))
    (prefix-span span (length name)
                 (if (pattern-constructor-at-sign-p span) 1 0))))

(defun pattern-projection-core (path span)
  (let ((core (make-core-var :index 0 :span span)))
    (dolist (key path core)
      (setf core (make-core-projection
                  :object core
                  :key key
                  :span span)))))

(defun make-pattern-binding-entry (name type path span
                                  &optional (multiplicity :default))
  (make-pattern-binding
   :name name
   :type type
   :core (pattern-projection-core path span)
   :multiplicity multiplicity
   :span span))

(defun ensure-unique-pattern-binding (name pattern seen)
  (when (member name seen :test #'string=)
    (elaborate-fail :duplicate-binding
                    (format nil "duplicate pattern binding ~S" name)
                    pattern
                    :details (list :name name)))
  (cons name seen))

(defun pattern-record-type (pattern subject-type)
  (let ((unwrapped (unwrap-semantic-newtype subject-type)))
    (unless (sem-record-type-p unwrapped)
      (elaborate-fail :not-a-record
                      "record pattern requires a record type"
                      pattern
                      :actual subject-type))
    unwrapped))

(defun record-field-projection-values (subject-value fields count)
  (loop for field in (subseq fields 0 count)
        collect (project-semantic-record
                 subject-value
                 (core-field-name field))))

(defun elaborate-pattern-node (state pattern subject-type subject-value path seen
                                &optional (multiplicity :default))
  (cond
    ((surface-variable-pattern-p pattern)
     (let* ((name (surface-variable-pattern-name pattern))
            (span (surface-variable-pattern-span pattern))
            (seen (ensure-unique-pattern-binding name pattern seen))
            (binding (make-pattern-binding-entry
                      name subject-type path span multiplicity)))
       (values (list binding) seen nil)))
    ((surface-wildcard-pattern-p pattern)
     (values nil seen nil))
    ((surface-named-pattern-p pattern)
     (let* ((name (surface-named-pattern-name pattern))
            (span (surface-named-pattern-span pattern))
            (name-span (prefix-span span (length name)))
            (seen (ensure-unique-pattern-binding name pattern seen))
            (whole (make-pattern-binding-entry
                    name subject-type path name-span multiplicity)))
       (multiple-value-bind (sub-bindings sub-seen sub-refutable)
           (elaborate-pattern-node
            state
            (surface-named-pattern-pattern pattern)
            subject-type subject-value path seen)
         (values (cons whole sub-bindings)
                 sub-seen
                 sub-refutable))))
    ((surface-record-pattern-p pattern)
     (let* ((record-type (pattern-record-type pattern subject-type))
            (fields (core-record-type-fields
                     (sem-record-type-term record-type)))
            (bindings nil)
            (refutable nil))
       (dolist (entry (surface-record-pattern-entries pattern))
         (let* ((key (surface-record-pattern-entry-key entry))
                (index (position key fields
                                 :key #'core-field-name
                                 :test #'equal)))
           (unless index
             (elaborate-fail :missing-field
                             (format nil "record type has no field ~S" key)
                             entry
                             :actual subject-type
                             :details (list :field key)))
           (let* ((prior-values
                    (record-field-projection-values
                     subject-value fields index))
                  (field-type
                    (instantiate-record-field-type
                     record-type index prior-values))
                  (field-value
                    (project-semantic-record subject-value key)))
             (multiple-value-bind (entry-bindings new-seen entry-refutable)
                 (elaborate-pattern-node
                  state
                  (surface-record-pattern-entry-pattern entry)
                  field-type field-value
                  (append path (list key))
                  seen
                  (core-field-multiplicity (nth index fields)))
               (setf bindings (append bindings entry-bindings)
                     seen new-seen
                     refutable (or refutable entry-refutable))))))
       (values bindings seen refutable)))
    ((surface-open-pattern-p pattern)
     (let* ((record-type (pattern-record-type pattern subject-type))
            (fields (core-record-type-fields
                     (sem-record-type-term record-type)))
            (name (surface-open-pattern-name pattern))
            (span (surface-open-pattern-span pattern))
            (bindings nil)
            (seen seen))
       (when name
         (setf seen (ensure-unique-pattern-binding name pattern seen))
         (push (make-pattern-binding-entry
                name subject-type path span multiplicity)
               bindings))
       (loop for field in fields
             for index from 0
             do
                (let* ((key (core-field-name field))
                       (prior-values
                         (record-field-projection-values
                          subject-value fields index))
                       (field-type
                         (instantiate-record-field-type
                          record-type index prior-values))
                       (field-span (or (core-field-span field) span)))
                  (setf seen (ensure-unique-pattern-binding
                              key pattern seen))
                  (push (make-pattern-binding-entry
                         key field-type (append path (list key))
                         field-span
                         (core-field-multiplicity field))
                        bindings)))
       (values (nreverse bindings) seen nil)))
    ((surface-constructor-pattern-p pattern)
     (elaborate-fail
      :unsupported-choice-pattern
      "constructor patterns require choice support"
      pattern
      :details (list :constructor (surface-constructor-pattern-name pattern)
                     :arguments (surface-constructor-pattern-arguments
                                 pattern))))
    (t
     (elaborate-fail :unsupported-syntax
                     "unsupported pattern form"
                     pattern))))

(defun elaborate-pattern (state context pattern subject-type
                          &optional (multiplicity :default))
  (let* ((context (ensure-kernel-context context))
         (subject-value
           (make-sem-neutral-var (kernel-context-depth context))))
    (multiple-value-bind (bindings seen refutable)
        (elaborate-pattern-node
         state pattern subject-type subject-value nil nil multiplicity)
      (declare (ignore seen))
      (let ((keyword-binding
              (find-if
               (lambda (binding)
                 (surface-keyword-name-p (pattern-binding-name binding)))
               bindings)))
        (when keyword-binding
          (elaborate-fail
           :reserved-name
           (format nil "keyword ~S cannot be used as a binding name"
                   (pattern-binding-name keyword-binding))
           pattern)))
      (make-pattern-plan
       :bindings bindings
       :irrefutable-p (not refutable)
       :refutable-p refutable
       :choice-p nil
       :span (surface-span pattern)))))

;;; Constructor-aware pattern matching compiler

(defun pattern-contains-constructor-p (pattern)
  (cond
    ((surface-constructor-pattern-p pattern) t)
    ((surface-list-pattern-p pattern) t)
    ((surface-named-pattern-p pattern)
     (pattern-contains-constructor-p
      (surface-named-pattern-pattern pattern)))
    ((surface-record-pattern-p pattern)
     (some (lambda (entry)
             (pattern-contains-constructor-p
              (surface-record-pattern-entry-pattern entry)))
           (surface-record-pattern-entries pattern)))
    ((surface-or-pattern-p pattern)
     (some #'pattern-contains-constructor-p
           (surface-or-pattern-alternatives pattern)))
    (t nil)))

(defun pattern-contains-refutable-p (pattern)
  (cond
    ((or (surface-constructor-pattern-p pattern)
         (surface-list-pattern-p pattern)
         (surface-literal-pattern-p pattern)
         (surface-range-pattern-p pattern)
         (surface-or-pattern-p pattern))
     t)
    ((surface-named-pattern-p pattern)
     (pattern-contains-refutable-p
      (surface-named-pattern-pattern pattern)))
    ((surface-record-pattern-p pattern)
     (some (lambda (entry)
             (pattern-contains-refutable-p
              (surface-record-pattern-entry-pattern entry)))
           (surface-record-pattern-entries pattern)))
    (t nil)))

;;; List-pattern desugaring, or-pattern expansion, and scalar literal/range helpers

(defun desugar-list-pattern (pattern)
  "Recursively desugar `surface-list-pattern` (`@[]`, `@[a, b]`, `@[a, ...rest]`)
into nested `Nil`/`Cons` `surface-constructor-pattern` nodes."
  (cond
    ((surface-list-pattern-p pattern)
     (let* ((span (surface-list-pattern-span pattern))
            (elements (mapcar #'desugar-list-pattern
                              (surface-list-pattern-elements pattern)))
            (tail (if (surface-list-pattern-tail pattern)
                      (desugar-list-pattern (surface-list-pattern-tail pattern))
                      (make-surface-constructor-pattern
                       :name "Nil"
                       :arguments nil
                       :span span))))
       (dolist (el (reverse elements) tail)
         (setf tail
               (make-surface-constructor-pattern
                :name "Cons"
                :arguments (list el tail)
                :span span)))))
    ((surface-named-pattern-p pattern)
     (make-surface-named-pattern
      :name (surface-named-pattern-name pattern)
      :pattern (desugar-list-pattern (surface-named-pattern-pattern pattern))
      :span (surface-named-pattern-span pattern)))
    ((surface-constructor-pattern-p pattern)
     (make-surface-constructor-pattern
      :name (surface-constructor-pattern-name pattern)
      :arguments (mapcar #'desugar-list-pattern
                         (surface-constructor-pattern-arguments pattern))
      :proof-arguments (mapcar #'desugar-list-pattern
                               (surface-constructor-pattern-proof-arguments pattern))
      :span (surface-constructor-pattern-span pattern)))
    ((surface-record-pattern-p pattern)
     (make-surface-record-pattern
      :entries (mapcar (lambda (entry)
                         (make-surface-record-pattern-entry
                          :key (surface-record-pattern-entry-key entry)
                          :pattern (desugar-list-pattern
                                    (surface-record-pattern-entry-pattern entry))
                          :span (surface-record-pattern-entry-span entry)))
                       (surface-record-pattern-entries pattern))
      :span (surface-record-pattern-span pattern)))
    ((surface-or-pattern-p pattern)
     (make-surface-or-pattern
      :alternatives (mapcar #'desugar-list-pattern
                            (surface-or-pattern-alternatives pattern))
      :span (surface-or-pattern-span pattern)))
    (t pattern)))

(defun pattern-bound-names (pattern)
  "Return sorted deduplicated list of variable names bound by PATTERN."
  (let ((names nil))
    (labels ((walk (p)
               (cond
                 ((surface-variable-pattern-p p)
                  (pushnew (surface-variable-pattern-name p) names :test #'string=))
                 ((surface-named-pattern-p p)
                  (pushnew (surface-named-pattern-name p) names :test #'string=)
                  (walk (surface-named-pattern-pattern p)))
                 ((surface-open-pattern-p p)
                  (when (surface-open-pattern-name p)
                    (pushnew (surface-open-pattern-name p) names :test #'string=)))
                 ((surface-constructor-pattern-p p)
                  (dolist (arg (surface-constructor-pattern-arguments p))
                    (walk arg))
                  (dolist (parg (surface-constructor-pattern-proof-arguments p))
                    (walk parg)))
                 ((surface-list-pattern-p p)
                  (dolist (el (surface-list-pattern-elements p))
                    (walk el))
                  (when (surface-list-pattern-tail p)
                    (walk (surface-list-pattern-tail p))))
                 ((surface-record-pattern-p p)
                  (dolist (entry (surface-record-pattern-entries p))
                    (walk (surface-record-pattern-entry-pattern entry))))
                 ((surface-or-pattern-p p)
                  (when (surface-or-pattern-alternatives p)
                    (walk (first (surface-or-pattern-alternatives p))))))))
      (walk pattern))
    (sort names #'string<)))

(defun validate-or-pattern-bindings (pattern)
  "Ensure every `surface-or-pattern` inside PATTERN binds the exact same variable set
across all its alternatives."
  (cond
    ((surface-or-pattern-p pattern)
     (let* ((alts (surface-or-pattern-alternatives pattern))
            (expected (when alts (pattern-bound-names (first alts)))))
       (dolist (alt alts)
         (validate-or-pattern-bindings alt)
         (unless (equal expected (pattern-bound-names alt))
           (elaborate-fail
            :or-pattern-binding-mismatch
            "all alternatives of an or-pattern must bind the same variables"
            pattern)))))
    ((surface-named-pattern-p pattern)
     (validate-or-pattern-bindings (surface-named-pattern-pattern pattern)))
    ((surface-constructor-pattern-p pattern)
     (dolist (arg (surface-constructor-pattern-arguments pattern))
       (validate-or-pattern-bindings arg))
     (dolist (parg (surface-constructor-pattern-proof-arguments pattern))
       (validate-or-pattern-bindings parg)))
    ((surface-list-pattern-p pattern)
     (dolist (el (surface-list-pattern-elements pattern))
       (validate-or-pattern-bindings el))
     (when (surface-list-pattern-tail pattern)
       (validate-or-pattern-bindings (surface-list-pattern-tail pattern))))
    ((surface-record-pattern-p pattern)
     (dolist (entry (surface-record-pattern-entries pattern))
       (validate-or-pattern-bindings
        (surface-record-pattern-entry-pattern entry))))))

(defun cartesian-expand-lists (lists)
  (if (null lists)
      (list nil)
      (let ((rest-prod (cartesian-expand-lists (rest lists))))
        (loop for item in (first lists)
              nconc (loop for tail in rest-prod
                          collect (cons item tail))))))

(defun expand-pattern-or (pattern)
  "Desugar list patterns, validate or-pattern bindings, and expand `|` into
a list of or-free patterns preserving left-to-right order."
  (let ((norm (desugar-list-pattern pattern)))
    (validate-or-pattern-bindings norm)
    (labels ((expand (p)
               (cond
                 ((surface-or-pattern-p p)
                  (mapcan #'expand (surface-or-pattern-alternatives p)))
                 ((surface-named-pattern-p p)
                  (mapcar (lambda (inner)
                            (make-surface-named-pattern
                             :name (surface-named-pattern-name p)
                             :pattern inner
                             :span (surface-named-pattern-span p)))
                          (expand (surface-named-pattern-pattern p))))
                 ((surface-constructor-pattern-p p)
                  (let ((arg-combos
                          (cartesian-expand-lists
                           (mapcar #'expand
                                   (surface-constructor-pattern-arguments p))))
                        (parg-combos
                          (cartesian-expand-lists
                           (mapcar #'expand
                                   (surface-constructor-pattern-proof-arguments p)))))
                    (loop for args in arg-combos
                          nconc (loop for pargs in parg-combos
                                      collect (make-surface-constructor-pattern
                                               :name (surface-constructor-pattern-name p)
                                               :arguments args
                                               :proof-arguments pargs
                                               :span (surface-constructor-pattern-span p))))))
                 ((surface-record-pattern-p p)
                  (let* ((entries (surface-record-pattern-entries p))
                         (entry-combos
                           (cartesian-expand-lists
                            (mapcar (lambda (entry)
                                      (mapcar (lambda (ep)
                                                (make-surface-record-pattern-entry
                                                 :key (surface-record-pattern-entry-key entry)
                                                 :pattern ep
                                                 :span (surface-record-pattern-entry-span entry)))
                                              (expand (surface-record-pattern-entry-pattern entry))))
                                    entries))))
                    (mapcar (lambda (es)
                              (make-surface-record-pattern
                               :entries es
                               :span (surface-record-pattern-span p)))
                            entry-combos)))
                 (t (list p)))))
      (expand norm))))

(defun expand-pattern-row-or (row)
  "Expand a row of patterns into 1+ or-free rows."
  (cartesian-expand-lists (mapcar #'expand-pattern-or row)))

(defun char->scalar-ordinal (ch)
  "Map a Unicode scalar value character to a contiguous integer in [0, #x10F7FF]."
  (let ((code (char-code ch)))
    (if (< code #xD800) code (- code #x800))))

(defun scalar-ordinal->char (ord)
  "Inverse of `char->scalar-ordinal`."
  (code-char (if (< ord #xD800) ord (+ ord #x800))))

(defun scalar-pattern-type-info (subject-type)
  "If SUBJECT-TYPE supports scalar literal/range patterns, return a plist describing
its kind, equality/less-than builtin IDs, and discrete domain bounds; otherwise NIL."
  (let* ((forced (unwrap-semantic-newtype (force-semantic-value subject-type)))
         (type-id (semantic-primitive-type-id forced)))
    (cond
      ((equal type-id "std:Char")
       (list :kind :character :type-id "std:Char"
             :eq-id "std:eqChar" :lt-id "std:ltChar"
             :min 0 :max #x10F7FF))
      ((equal type-id "std:String")
       (list :kind :string :type-id "std:String"
             :eq-id "std:eqString" :lt-id nil
             :min nil :max nil))
      ((equal type-id "std:Int")
       (list :kind :integer :type-id "std:Int"
             :eq-id "std:eqInt" :lt-id "std:ltInt"
             :min nil :max nil))
      ((stringp type-id)
       (let ((desc (builtin-numeric-type-descriptor-by-id type-id)))
         (when (and desc (eq (getf desc :kind) :integer) (getf desc :bits))
           (multiple-value-bind (lo hi)
               (builtin-fixed-integer-range (getf desc :bits) (getf desc :signed))
             (let ((suffix (getf desc :suffix)))
               (list :kind :integer :type-id type-id
                     :eq-id (format nil "std:eq~A" suffix)
                     :lt-id (format nil "std:lt~A" suffix)
                     :min lo :max hi))))))
      (t nil))))

(defun validate-literal-or-range-pattern (pattern info subject-type)
  "Validate that literal/range PATTERN matches scalar type INFO and lies in bounds."
  (unless info
    (elaborate-fail
     :type-mismatch
     "literal or range pattern requires Char, String, or a primitive integer type"
     pattern
     :actual subject-type))
  (let ((expected-kind (getf info :kind))
        (min-val (getf info :min))
        (max-val (getf info :max))
        (type-id (getf info :type-id)))
    (cond
      ((surface-literal-pattern-p pattern)
       (unless (eq (surface-literal-pattern-kind pattern) expected-kind)
         (elaborate-fail
          :type-mismatch
          (format nil "literal pattern of kind ~A cannot match ~A"
                  (surface-literal-pattern-kind pattern) type-id)
          pattern
          :expected subject-type))
       (when (and (eq expected-kind :integer) min-val max-val)
         (let ((v (surface-literal-pattern-value pattern)))
           (unless (<= min-val v max-val)
             (elaborate-fail
              :integer-literal-out-of-range
              (format nil "integer literal ~D is outside the range of ~A"
                      v type-id)
              pattern
              :expected subject-type
              :details (list :value v :minimum min-val :maximum max-val))))))
      ((surface-range-pattern-p pattern)
       (unless (and (getf info :lt-id)
                    (eq (surface-range-pattern-kind pattern) expected-kind))
         (elaborate-fail
          :type-mismatch
          (format nil "range pattern of kind ~A cannot match ~A"
                  (surface-range-pattern-kind pattern) type-id)
          pattern
          :expected subject-type))
       (let ((start (surface-range-pattern-start pattern))
             (end (surface-range-pattern-end pattern)))
         (when start
           (validate-literal-or-range-pattern start info subject-type))
         (when end
           (validate-literal-or-range-pattern end info subject-type))
         (when (and start end)
           (let ((lo (if (eq expected-kind :character)
                         (char->scalar-ordinal (surface-literal-pattern-value start))
                         (surface-literal-pattern-value start)))
                 (hi (if (eq expected-kind :character)
                         (char->scalar-ordinal (surface-literal-pattern-value end))
                         (surface-literal-pattern-value end))))
             (when (> lo hi)
               (elaborate-fail
                :invalid-range-pattern
                "range pattern lower bound must be less than or equal to upper bound"
                pattern)))))))))

(defun scalar-pattern-core-literal (lit-pat span)
  (make-core-literal
   :kind (surface-literal-pattern-kind lit-pat)
   :value (surface-literal-pattern-value lit-pat)
   :span span))

(defun build-bool-case-core (state depth cond-core true-body false-body result-type-value span)
  (let* ((global-env (elaboration-state-global-env state))
         (bool-type (kernel-primitive-type global-env *bool-type-id*))
         (bool-owner (readback-value bool-type depth))
         (result-term (readback-value result-type-value depth))
         (motive (make-case-motive cond-core bool-type result-term depth span)))
    (make-core-case
     :scrutinee cond-core
     :scrutinee-type bool-owner
     :result-type result-term
     :motive motive
     :alternatives
     (list
      (make-core-case-alternative
       :constructor-name "True"
       :constructor-unique-id *true-constructor-unique-id*
       :binders nil
       :body true-body
       :span span)
      (make-core-case-alternative
       :constructor-name "False"
       :constructor-unique-id *false-constructor-unique-id*
       :binders nil
       :body false-body
       :span span))
     :span span)))

(defun build-literal-pattern-case
    (state depth subject-core pattern info then-core else-core result-type-value span)
  "Emit nested `std:Bool` `core-case` testing SUBJECT-CORE against literal/range PATTERN."
  (cond
    ((surface-literal-pattern-p pattern)
     (let ((cond-core
             (make-core-app-group
              :function (make-core-global :id (getf info :eq-id) :span span)
              :arguments (list subject-core
                               (scalar-pattern-core-literal pattern span))
              :span span)))
       (build-bool-case-core
        state depth cond-core then-core else-core result-type-value span)))
    ((surface-range-pattern-p pattern)
     (let ((start (surface-range-pattern-start pattern))
           (end (surface-range-pattern-end pattern))
           (lt-id (getf info :lt-id)))
       (cond
         ;; `..hi`: matches iff NOT (hi < subject)
         ((null start)
          (let ((gt-hi (make-core-app-group
                        :function (make-core-global :id lt-id :span span)
                        :arguments (list (scalar-pattern-core-literal end span)
                                         subject-core)
                        :span span)))
            (build-bool-case-core
             state depth gt-hi else-core then-core result-type-value span)))
         ;; `lo..`: matches iff NOT (subject < lo)
         ((null end)
          (let ((lt-lo (make-core-app-group
                        :function (make-core-global :id lt-id :span span)
                        :arguments (list subject-core
                                         (scalar-pattern-core-literal start span))
                        :span span)))
            (build-bool-case-core
             state depth lt-lo else-core then-core result-type-value span)))
         ;; `lo..hi`: matches iff NOT (subject < lo) AND NOT (hi < subject)
         (t
          (let* ((gt-hi (make-core-app-group
                         :function (make-core-global :id lt-id :span span)
                         :arguments (list (scalar-pattern-core-literal end span)
                                          subject-core)
                         :span span))
                 (upper-check
                   (build-bool-case-core
                    state depth gt-hi else-core then-core result-type-value span))
                 (lt-lo (make-core-app-group
                         :function (make-core-global :id lt-id :span span)
                         :arguments (list subject-core
                                          (scalar-pattern-core-literal start span))
                         :span span)))
            (build-bool-case-core
             state depth lt-lo else-core upper-check result-type-value span))))))))

(defun scalar-pattern-interval (pattern info)
  "Convert a literal or range PATTERN into a discrete interval (lo . hi),
using :neg-inf / :pos-inf for open bounds on unbounded types."
  (let ((kind (getf info :kind))
        (dom-min (or (getf info :min) :neg-inf))
        (dom-max (or (getf info :max) :pos-inf)))
    (flet ((lit-ord (lit)
             (if (eq kind :character)
                 (char->scalar-ordinal (surface-literal-pattern-value lit))
                 (surface-literal-pattern-value lit))))
      (cond
        ((surface-literal-pattern-p pattern)
         (let ((v (lit-ord pattern)))
           (cons v v)))
        ((surface-range-pattern-p pattern)
         (let ((start (surface-range-pattern-start pattern))
               (end (surface-range-pattern-end pattern)))
           (cons (if start (lit-ord start) dom-min)
                 (if end (lit-ord end) dom-max))))
        (t nil)))))

(defun discrete-bound-< (a b)
  (cond
    ((eq a b) nil)
    ((eq a :neg-inf) t)
    ((eq b :neg-inf) nil)
    ((eq a :pos-inf) nil)
    ((eq b :pos-inf) t)
    (t (< a b))))

(defun discrete-bound-max (a b)
  (if (discrete-bound-< a b) b a))

(defun discrete-intervals-adjacent-or-overlapping-p (prev-hi next-lo)
  (cond
    ((or (eq prev-hi :pos-inf) (eq next-lo :neg-inf)) t)
    ((or (eq prev-hi :neg-inf) (eq next-lo :pos-inf)) nil)
    (t (<= next-lo (1+ prev-hi)))))

(defun merge-discrete-intervals (intervals)
  "Sort and merge overlapping or adjacent discrete closed intervals (lo . hi)."
  (when intervals
    (let* ((sorted (sort (copy-list intervals)
                         (lambda (a b)
                           (or (discrete-bound-< (car a) (car b))
                               (and (equal (car a) (car b))
                                    (discrete-bound-< (cdr a) (cdr b)))))))
           (merged (list (first sorted))))
      (dolist (iv (rest sorted))
        (let ((cur (first merged)))
          (if (discrete-intervals-adjacent-or-overlapping-p (cdr cur) (car iv))
              (setf (first merged)
                    (cons (car cur) (discrete-bound-max (cdr cur) (cdr iv))))
              (push iv merged))))
      (nreverse merged))))

(defun discrete-intervals-cover-domain-p (intervals info)
  (let* ((dom-min (or (getf info :min) :neg-inf))
         (dom-max (or (getf info :max) :pos-inf))
         (merged (merge-discrete-intervals intervals)))
    (and (= 1 (length merged))
         (equal (caar merged) dom-min)
         (equal (cdar merged) dom-max))))

(defun scalar-pattern-equal-p (a b)
  (cond
    ((and (surface-literal-pattern-p a) (surface-literal-pattern-p b))
     (and (eq (surface-literal-pattern-kind a) (surface-literal-pattern-kind b))
          (equal (surface-literal-pattern-value a) (surface-literal-pattern-value b))))
    ((and (surface-range-pattern-p a) (surface-range-pattern-p b))
     (and (eq (surface-range-pattern-kind a) (surface-range-pattern-kind b))
          (if (surface-range-pattern-start a)
              (and (surface-range-pattern-start b)
                   (scalar-pattern-equal-p (surface-range-pattern-start a)
                                           (surface-range-pattern-start b)))
              (null (surface-range-pattern-start b)))
          (if (surface-range-pattern-end a)
              (and (surface-range-pattern-end b)
                   (scalar-pattern-equal-p (surface-range-pattern-end a)
                                           (surface-range-pattern-end b)))
              (null (surface-range-pattern-end b)))))
    (t nil)))

(defun effective-pattern-binding-multiplicity (binding)
  (if (or (mc-erased-type-p (pattern-binding-type binding))
          (eq (pattern-binding-multiplicity binding) :erased))
      :erased
      (pattern-binding-multiplicity binding)))

(defun ensure-unique-match-binding (name bindings pattern)
  (when (find name bindings
              :key #'pattern-binding-name
              :test #'string=)
    (elaborate-fail :duplicate-binding
                    (format nil "duplicate pattern binding ~S" name)
                    pattern
                    :details (list :name name)))
  bindings)

(defun make-match-binding-binder (binding depth)
  (make-core-binder
   :name (pattern-binding-name binding)
   :type (readback-value (pattern-binding-type binding) depth)
   :multiplicity (effective-pattern-binding-multiplicity binding)
   :visibility :explicit
   :span (pattern-binding-span binding)))

(defun extend-match-context (state context bindings)
  (let ((current (ensure-kernel-context context))
        (index 0)
        (global-env (elaboration-state-global-env state)))
    (dolist (binding bindings current)
      (let* ((core (core-shift (pattern-binding-core binding) index 0))
             (definition
               (handler-case
                   (eval-core core (kernel-env-for-context current) global-env)
                 (core-eval-error () nil))))
        (setf current
              (kernel-context-extend
               current
               (pattern-binding-name binding)
               (pattern-binding-type binding)
               :multiplicity (effective-pattern-binding-multiplicity binding)
               :definition definition
               :span (pattern-binding-span binding)))
        (incf index)))))

(defun wrap-match-bindings (inner bindings leaf-depth)
  (let ((body inner)
        (specs (loop for binding in bindings
                     for index from 0
                     collect (list binding index))))
    (dolist (spec (reverse specs) body)
      (let* ((binding (first spec))
             (index (second spec))
             (binder (make-match-binding-binder binding (+ leaf-depth index)))
             (value (core-shift (pattern-binding-core binding) index 0)))
        (setf body
              (make-core-let
               :binder binder
               :value value
               :body body
               :span (pattern-binding-span binding)))))))

(defun pattern-record-field-info (subject-type subject-value key)
  (let* ((fields (core-record-type-fields
                  (sem-record-type-term subject-type)))
         (index (position key fields
                          :key #'core-field-name
                          :test #'equal)))
    (unless index
      (elaborate-fail :missing-field
                      (format nil "record type has no field ~S" key)
                      nil))
    (let ((field-type (instantiate-record-field-type
                       subject-type index
                       (record-field-projection-values
                        subject-value fields index)))
          (field-value (project-semantic-record subject-value key)))
      (values field-type field-value))))

(defun copy-pattern-binding-shifted (binding shift)
  (make-pattern-binding
   :name (pattern-binding-name binding)
   :type (pattern-binding-type binding)
   :core (if (zerop shift)
             (pattern-binding-core binding)
             (core-shift (pattern-binding-core binding) shift 0))
   :multiplicity (pattern-binding-multiplicity binding)
   :span (pattern-binding-span binding)))

(defun shift-match-item (item shift)
  (if (zerop shift)
      item
      (list (first item)
            (core-shift (second item) shift 0)
            (third item)
            (fourth item)
            (fifth item))))

(defun apply-match-refinements (value refinements)
  (dolist (refinement refinements value)
    (setf value
          (kernel-subst-semantic value
                                 (car refinement)
                                 (cdr refinement)))))

(defun refine-match-item (item refinements)
  (if (null refinements)
      item
      (list (first item)
            (second item)
            (apply-match-refinements (third item) refinements)
            (fourth item)
            (fifth item))))

(defun refine-match-items (items refinements)
  (if (null refinements)
      items
      (mapcar (lambda (item)
                (refine-match-item item refinements))
              items)))

(defun core-abstract-variable (term variable-index)
  (core-walk
   term
   (lambda (var depth)
     (let ((index (core-var-index var)))
       (cond
         ((= index (+ variable-index depth))
          (make-core-var :index depth :span (core-var-span var)))
         ((>= index depth)
          (make-core-var :index (1+ index) :span (core-var-span var)))
         (t var))))
   0))

(defun make-case-motive (subject-core subject-type result-type-term depth span)
  (let ((binder
          (make-core-binder
           :name "$case-scrutinee"
           :type (readback-value subject-type depth)
           :multiplicity (if (mc-erased-type-p subject-type)
                             :erased
                             :default)
           :visibility :explicit
           :span span)))
    (make-core-lam-group
     :binders (list binder)
     :body (if (core-var-p subject-core)
               (core-abstract-variable
                result-type-term (core-var-index subject-core))
               (core-shift result-type-term 1 0))
     :span span)))

(defun ensure-match-result-compatible (state context matched-type fallback-type node)
  (when fallback-type
    (ensure-elaborate-type-compatible
     state matched-type fallback-type context
     (kernel-context-depth context)
     (surface-span node) node
     :code :branch-type-mismatch)))

(declaim (ftype (function (t t t t t t t t t t t t t &optional t)
                          (values t t))
                compile-pattern-match)
         (ftype (function (t t t t t t t t t t) (values t t))
                compile-pattern-items))

(defun compile-pattern-items
    (state context items bindings on-fail-core on-fail-type fail-depth
     result-type-value result-type-term success-fn)
  (if (null items)
      (funcall success-fn context bindings nil result-type-value)
      (let* ((depth (kernel-context-depth context))
             (item (first items))
             (rest-items (rest items)))
        (compile-pattern-match
         state context
         (second item) (third item) (fourth item) (first item)
         bindings on-fail-core on-fail-type fail-depth
         result-type-value result-type-term
         (lambda (next-context next-bindings refinements next-result-type)
           (let* ((new-depth (kernel-context-depth next-context))
                  (shift (- new-depth depth))
                  (next-result-type (or next-result-type result-type-value))
                  (shifted-rest
                    (mapcar (lambda (remaining)
                              (shift-match-item remaining shift))
                            rest-items))
                  (refined-rest
                    (refine-match-items shifted-rest refinements))
                  (shifted-result-term
                    (when result-type-term
                      (core-shift result-type-term shift 0))))
             (compile-pattern-items
              state next-context
              refined-rest
              next-bindings on-fail-core on-fail-type fail-depth
              next-result-type shifted-result-term success-fn)))
         (or (fifth item) :default)))))

(defun pattern-constructor-all-arguments (pattern spec span)
  (let* ((runtime-arity (core-constructor-spec-runtime-arity spec))
         (proof-arity (core-constructor-spec-proof-arity spec))
         (runtime-args (surface-constructor-pattern-arguments pattern))
         (proof-args (surface-constructor-pattern-proof-arguments pattern)))
    (unless (= (length runtime-args) runtime-arity)
      (elaborate-fail
       :constructor-arity
       (format nil
               "constructor ~S expects ~D payload~%got ~D pattern arguments"
               (core-constructor-spec-name spec)
               runtime-arity
               (length runtime-args))
       pattern
       :details (list :expected runtime-arity
                      :actual (length runtime-args))))
    (cond
      ((null proof-args)
       (append runtime-args
               (loop repeat proof-arity
                     collect (make-surface-wildcard-pattern :span span))))
      ((= (length proof-args) proof-arity)
       (append runtime-args proof-args))
      (t
       (elaborate-fail
        :constructor-arity
        (format nil
                "constructor ~S expects ~D proof pattern~:P, got ~D"
                (core-constructor-spec-name spec)
                proof-arity
                (length proof-args))
        pattern
        :details (list :expected proof-arity
                       :actual (length proof-args)))))))

(defun family-pattern-branch-context-and-binders
    (context info plan all-substs context-substitutions depth span)
  (declare (ignore info))
  (let* ((refined-outer
           (family-case-context-refine context context-substitutions))
         (plan-index-types
           (family-case-plan-index-binder-types plan all-substs))
         (payload-types
           (family-case-plan-payload-types plan all-substs))
         (index-binders nil)
         (idx-context refined-outer))
    (loop for ty in plan-index-types
          for j from 0
          do (let ((b (make-core-binder
                       :name (format nil "$pattern-index~D" j)
                       :type (readback-value ty (+ depth j))
                       :multiplicity :erased
                       :visibility :explicit
                       :span span)))
               (setf index-binders (append index-binders (list b)))
               (setf idx-context
                     (kernel-context-extend
                      idx-context (core-binder-name b) ty
                      :multiplicity :erased :visibility :explicit
                      :span span))))
    (let ((binders nil)
          (branch-context idx-context))
      (loop for payload-type in payload-types
            for index from 0
            do (let* ((spec (core-family-branch-plan-spec plan))
                      (payload-mult
                        (effective-constructor-payload-multiplicity
                         payload-type
                         (core-constructor-payload-multiplicity spec index)))
                      (b (make-core-binder
                          :name (format nil "$pattern-payload~D" index)
                          :type (readback-value payload-type (+ depth (length index-binders) index))
                          :multiplicity (if (mc-erased-type-p payload-type)
                                            :erased
                                            payload-mult)
                          :visibility :explicit
                          :span span)))
                 (setf binders (append binders (list b)))
                 (setf branch-context
                       (kernel-context-extend
                        branch-context (core-binder-name b) payload-type
                        :multiplicity (core-binder-multiplicity b)
                        :visibility (core-binder-visibility b)
                        :span span))))
      (let* ((spec (core-family-branch-plan-spec plan))
             (runtime-count (length payload-types))
             (proof-binders (core-constructor-spec-proof-binders spec))
             (all-payload-types payload-types))
        (when proof-binders
          (let* ((bc (length index-binders))
                 (branch-choice
                   (family-apply-substs
                    (core-family-branch-plan-choice-type plan) all-substs))
                 (runtime-neutrals
                   (loop for i from 0 below runtime-count
                         collect (make-sem-neutral-var (+ depth bc i))))
                 (choice-global-env (sem-choice-type-global-env branch-choice))
                 (proof-env (semantic-env-extend
                             (sem-choice-type-env branch-choice)
                             runtime-neutrals))
                 (proof-types nil))
            (loop for pb in proof-binders
                  for j from 0
                  do (let* ((pty (force-semantic-value
                                  (eval-core (core-binder-type pb)
                                             proof-env choice-global-env)))
                            (b (make-core-binder
                                :name (format nil "$pattern-proof~D" j)
                                :type (readback-value
                                       pty (+ depth bc runtime-count j))
                                :multiplicity :erased
                                :visibility :explicit
                                :span span)))
                       (push pty proof-types)
                       (setf binders (append binders (list b)))
                       (setf branch-context
                             (kernel-context-extend
                              branch-context (core-binder-name b) pty
                              :multiplicity :erased
                              :visibility :explicit
                              :span span))
                       (setf proof-env
                             (semantic-env-extend
                              proof-env
                              (list (make-sem-neutral-var
                                     (+ depth bc runtime-count j)))))))
            (setf all-payload-types
                  (append payload-types (nreverse proof-types)))))
        (values branch-context index-binders binders all-payload-types)))))

(defun family-pattern-type-mentions-branch-level-p (value bc depth target-level)
  (or (loop for j from 0 below bc
            thereis (kernel-semantic-contains-level-p value (+ depth j)))
      (and (integerp target-level)
           (kernel-semantic-contains-level-p value target-level))))

(defun family-pattern-other-alternatives
    (context info name spine-args depth on-fail-core fail-depth span)
  (let ((result nil))
    (dolist (cand (family-case-all-candidates info) (nreverse result))
      (let* ((cspec (cdr cand))
             (cname (core-constructor-spec-name cspec))
             (cuid (core-constructor-spec-unique-id cspec)))
        (unless (string= cname name)
          (let ((cplan (family-case-branch-plan info cname cuid depth)))
            (when cplan
              (multiple-value-bind (cst cctx csubs)
                  (family-case-unify-branch cplan spine-args depth)
                (unless (eq cst :impossible)
                  (multiple-value-bind (cbctx cibs cpbs)
                      (family-pattern-branch-context-and-binders
                       context info cplan csubs cctx depth span)
                    (let ((cdalt (kernel-context-depth cbctx)))
                      (push
                       (make-core-case-alternative
                        :constructor-name cname
                        :constructor-unique-id cuid
                        :binders cpbs
                        :index-binders cibs
                        :body (core-shift on-fail-core (max 0 (- cdalt fail-depth)) 0)
                        :span span)
                       result))))))))))))

(defun compile-family-constructor-pattern
    (state context subject-core subject-type info pattern bindings
     on-fail-core on-fail-type fail-depth result-type-value result-type-term
     success-fn)
  (declare (ignore result-type-term))
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (name (surface-constructor-pattern-name pattern))
         (span (surface-span pattern))
         (uid nil))
    (dolist (c (family-case-all-candidates info))
      (when (string= (core-constructor-spec-name (cdr c)) name)
        (setf uid (core-constructor-spec-unique-id (cdr c)))))
    (let ((plan (family-case-branch-plan info name uid depth)))
      (unless plan
        (elaborate-fail :unknown-constructor
                        (format nil "indexed family has no constructor ~S" name)
                        pattern
                        :details (list :name name)))
      (multiple-value-bind (status context-substitutions all-substs)
          (family-case-unify-branch plan (core-family-info-spine-args info) depth)
        (cond
          ((eq status :impossible)
           (unless on-fail-core
             (elaborate-fail :non-exhaustive-pattern
                             "pattern is impossible on this index type"
                             pattern))
           (let ((shifted (core-shift on-fail-core (max 0 (- depth fail-depth)) 0)))
             (values shifted
                     (or result-type-value on-fail-type
                         (infer-core-term global-env context shifted)))))
          (t
           (multiple-value-bind (base-branch-context index-binders binders payload-types)
               (family-pattern-branch-context-and-binders
                context info plan all-substs context-substitutions depth span)
             (let* ((bc (length index-binders))
                    (payload-count (length payload-types))
                    (payload-neutral-values
                      (loop for j from 0 below payload-count
                            collect (make-sem-neutral-var (+ depth bc j))))
                    (branch-choice
                      (family-apply-substs
                       (core-family-branch-plan-choice-type plan) all-substs))
                    (constructor-value
                      (make-sem-constructor
                       :owner branch-choice :owner-term nil :name name :unique-id uid
                       :arguments payload-neutral-values :term nil :span span))
                    (target-level
                      (when (core-var-p subject-core)
                        (- depth 1 (core-var-index subject-core))))
                    (subject-refinements
                      (when (and (integerp target-level) (>= target-level 0))
                        (list (cons target-level constructor-value))))
                    (branch-context
                      (if subject-refinements
                          (kernel-refine-context base-branch-context target-level constructor-value)
                          base-branch-context))
                    (spec (core-family-branch-plan-spec plan))
                    (runtime-arity (core-constructor-spec-runtime-arity spec))
                    (all-arguments
                      (pattern-constructor-all-arguments pattern spec span))
                    (items
                      (loop for argument in all-arguments
                            for payload-type in payload-types
                            for index from 0
                            collect
                            (list argument
                                  (make-core-var
                                   :index (- payload-count 1 index)
                                   :span (surface-span argument))
                                  (apply-match-refinements payload-type subject-refinements)
                                  (nth index payload-neutral-values)
                                  (if (>= index runtime-arity)
                                      :erased
                                      (effective-constructor-payload-multiplicity
                                       payload-type
                                       (core-constructor-payload-multiplicity spec index))))))
                    (shifted-bindings
                      (mapcar (lambda (binding)
                                (copy-pattern-binding-shifted binding (+ payload-count bc)))
                              bindings))
                    (refined-result-type
                      (when result-type-value
                        (apply-match-refinements result-type-value context-substitutions))))
               (multiple-value-bind (matched-core matched-type)
                   (compile-pattern-items
                    state branch-context items shifted-bindings
                    on-fail-core on-fail-type fail-depth
                    refined-result-type
                    (when refined-result-type
                      (readback-value refined-result-type (+ depth bc payload-count)))
                    (lambda (leaf-context leaf-bindings inner-refinements
                             inner-result-type)
                      (funcall success-fn leaf-context leaf-bindings
                               (append context-substitutions inner-refinements)
                               inner-result-type)))
                 (let ((outer-result-type (or result-type-value matched-type)))
                   (when (and (null result-type-value)
                              (family-pattern-type-mentions-branch-level-p
                               matched-type bc depth target-level))
                     (elaborate-fail
                      :type-mismatch
                      "let pattern result type depends on branch index refinement; add an explicit type annotation"
                      pattern))
                   (let* ((result-term
                            (readback-value outer-result-type depth))
                          (motive
                            (make-case-motive subject-core subject-type result-term depth span))
                          (other-alternatives
                            (when on-fail-core
                              (family-pattern-other-alternatives
                               context info name (core-family-info-spine-args info)
                               depth on-fail-core fail-depth span))))
                     (record-semantic-occurrence
                      state :name name
                      :span (pattern-constructor-name-span pattern)
                      :target-kind :constructor
                      :target-id (core-constructor-spec-unique-id spec)
                      :type (constructor-callable-type
                             state branch-context branch-choice spec payload-types)
                      :context branch-context)
                     (values
                      (make-core-case
                       :scrutinee subject-core
                       :scrutinee-type (readback-value subject-type depth)
                       :result-type result-term
                       :motive motive
                       :alternatives (append (list (make-core-case-alternative
                                                    :constructor-name name
                                                    :constructor-unique-id uid
                                                    :binders binders
                                                    :index-binders index-binders
                                                    :body matched-core
                                                    :span span))
                                             other-alternatives)
                       :span span)
                      outer-result-type))))))))))))

(defun compile-constructor-pattern
    (state context subject-core subject-type subject-value pattern bindings
     on-fail-core on-fail-type fail-depth result-type-value result-type-term
     success-fn)
  (declare (ignore subject-value))
  (let* ((global-env (elaboration-state-global-env state))
         (choice-type (kernel-resolve-choice-value global-env subject-type)))
    (unless choice-type
      (let ((info (family-case-schemas global-env (force-semantic-value subject-type))))
        (if info
            (return-from compile-constructor-pattern
              (compile-family-constructor-pattern
               state context subject-core subject-type info pattern bindings
               on-fail-core on-fail-type fail-depth result-type-value result-type-term
               success-fn))
            (elaborate-fail :not-a-choice
                            "constructor pattern requires a choice type"
                            pattern
                            :actual subject-type))))
    (let* ((name (surface-constructor-pattern-name pattern))
           (specs (sem-choice-constructor-specs choice-type))
           (spec (find-if (lambda (candidate)
                            (string= (core-constructor-spec-name candidate)
                                     name))
                          specs)))
      (unless spec
        (elaborate-fail :unknown-constructor
                        (format nil "choice has no constructor ~S" name)
                        pattern
                        :details (list :name name)))
      (let* ((runtime-types (eval-choice-payload-types choice-type spec))
             (proof-binders (core-constructor-spec-proof-binders spec))
             (all-arguments
               (pattern-constructor-all-arguments
                pattern spec (surface-span pattern))))
        (record-semantic-occurrence
         state :name name
         :span (pattern-constructor-name-span pattern)
         :target-kind :constructor
         :target-id (core-constructor-spec-unique-id spec)
         :type (constructor-callable-type
                state context choice-type spec runtime-types)
         :context context)
        (let* ((depth (kernel-context-depth context))
               (runtime-count (length runtime-types))
               (runtime-binders
                 (loop for index from 0 below runtime-count
                       for payload-type in runtime-types
                       for payload-mult =
                         (effective-constructor-payload-multiplicity
                          payload-type
                          (core-constructor-payload-multiplicity
                           spec index))
                       collect (make-core-binder
                                :name (format nil "$pattern-payload~D" index)
                                :type (readback-value payload-type (+ depth index))
                                :multiplicity
                                (if (mc-erased-type-p payload-type)
                                    :erased
                                    payload-mult)
                                :visibility :explicit)))
               (alt-context context)
               (proof-types nil)
               (proof-core-binders nil))
          (loop for binder in runtime-binders
                for payload-type in runtime-types
                do (setf alt-context
                         (kernel-context-extend
                          alt-context
                          (core-binder-name binder)
                          payload-type
                          :multiplicity (core-binder-multiplicity binder)
                          :visibility (core-binder-visibility binder)
                          :span (core-binder-span binder))))
          (when proof-binders
            (let* ((runtime-neutrals
                     (loop for i from 0 below runtime-count
                           collect (make-sem-neutral-var (+ depth i))))
                   (choice-global-env (sem-choice-type-global-env choice-type))
                   (proof-env (semantic-env-extend
                               (sem-choice-type-env choice-type)
                               runtime-neutrals)))
              (loop for pb in proof-binders
                    for j from 0
                    do (let* ((pty (force-semantic-value
                                    (eval-core (core-binder-type pb)
                                               proof-env choice-global-env)))
                              (b (make-core-binder
                                  :name (format nil "$pattern-proof~D" j)
                                  :type (readback-value
                                         pty (+ depth runtime-count j))
                                  :multiplicity :erased
                                  :visibility :explicit)))
                         (push pty proof-types)
                         (push b proof-core-binders)
                         (setf alt-context
                               (kernel-context-extend
                                alt-context (core-binder-name b) pty
                                :multiplicity :erased
                                :visibility :explicit))
                         (setf proof-env
                               (semantic-env-extend
                                proof-env
                                (list (make-sem-neutral-var
                                       (+ depth runtime-count j)))))))
              (setf proof-types (nreverse proof-types)
                    proof-core-binders (nreverse proof-core-binders))))
          (let* ((binders (append runtime-binders proof-core-binders))
                 (payload-types (append runtime-types proof-types))
                 (payload-count (length payload-types))
                 (payload-neutral-values
                   (loop for index from 0 below payload-count
                         collect (make-sem-neutral-var (+ depth index))))
                 (constructor-value
                   (make-sem-constructor
                    :owner choice-type
                    :owner-term
                    (handler-case
                        (readback-value choice-type depth)
                      (core-eval-error ()
                        (make-core-global :id "<choice>")))
                    :name (core-constructor-spec-name spec)
                    :unique-id (core-constructor-spec-unique-id spec)
                    :arguments payload-neutral-values
                    :term nil
                    :span (surface-span pattern)))
                 (target-level
                   (when (core-var-p subject-core)
                     (- depth 1 (core-var-index subject-core))))
                 (refinements
                   (when (and (integerp target-level)
                              (>= target-level 0))
                     (list (cons target-level constructor-value))))
                 (refined-alt-context
                   (if refinements
                       (kernel-refine-context
                        alt-context target-level constructor-value)
                       alt-context))
                 (refined-result-type
                   (when result-type-value
                     (apply-match-refinements
                      result-type-value refinements)))
                 (shifted-bindings
                   (mapcar (lambda (binding)
                             (copy-pattern-binding-shifted
                              binding payload-count))
                           bindings))
                 (items
                   (loop for argument in all-arguments
                         for payload-type in payload-types
                         for index from 0
                         collect (list argument
                                       (make-core-var
                                        :index (- payload-count 1 index)
                                        :span (surface-span argument))
                                       (apply-match-refinements
                                        payload-type refinements)
                                       (make-sem-neutral-var (+ depth index))
                                       (if (>= index runtime-count)
                                           :erased
                                           (effective-constructor-payload-multiplicity
                                            payload-type
                                            (core-constructor-payload-multiplicity
                                             spec index)))))))
            (multiple-value-bind (matched-core matched-type)
                (compile-pattern-items
                 state refined-alt-context items shifted-bindings
                 on-fail-core on-fail-type fail-depth
                 refined-result-type
                 (when result-type-term
                   (core-shift result-type-term payload-count 0))
                 (lambda (leaf-context leaf-bindings inner-refinements
                          inner-result-type)
                   (funcall success-fn
                            leaf-context leaf-bindings
                            (append refinements inner-refinements)
                            inner-result-type)))
              (when (and on-fail-type (null refinements))
                (ensure-match-result-compatible
                 state context matched-type on-fail-type pattern))
              (let* ((final-type (or refined-result-type matched-type))
                     (other-specs (remove spec specs))
                     (other-alternatives
                       (when on-fail-core
                         (loop for other in other-specs
                               collect
                               (let* ((other-types
                                        (eval-choice-payload-types
                                         choice-type other))
                                      (other-binders
                                        (loop for index from 0
                                              below (length other-types)
                                              for payload-type in other-types
                                              collect
                                              (make-core-binder
                                               :name
                                               (format nil
                                                       "$pattern-other~D"
                                                       index)
                                               :type
                                               (readback-value payload-type (+ depth index))
                                               :multiplicity
                                               (if (mc-erased-type-p
                                                    payload-type)
                                                   :erased
                                                   :default)
                                               :visibility :explicit)))
                                      (shift
                                        (- (+ depth (length other-types))
                                           fail-depth)))
                                 (make-core-case-alternative
                                  :constructor-name
                                  (core-constructor-spec-name other)
                                  :constructor-unique-id
                                  (core-constructor-spec-unique-id other)
                                  :binders other-binders
                                  :body (core-shift on-fail-core
                                                    (max 0 shift)
                                                    0)
                                  :span (surface-span pattern))))))
                     (matched-alternative
                       (make-core-case-alternative
                        :constructor-name
                        (core-constructor-spec-name spec)
                        :constructor-unique-id
                        (core-constructor-spec-unique-id spec)
                        :binders binders
                        :body matched-core
                        :span (surface-span pattern)))
                     (alternatives
                       (append (list matched-alternative)
                               other-alternatives))
                     (result-term
                       (readback-value (or result-type-value final-type) depth))
                     (motive
                       (make-case-motive
                        subject-core subject-type result-term
                        depth (surface-span pattern)))
                     (case-core
                       (make-core-case
                        :scrutinee subject-core
                        :scrutinee-type
                        (readback-value choice-type depth)
                        :result-type result-term
                        :motive motive
                        :alternatives alternatives
                        :span (surface-span pattern))))
                (values case-core final-type)))))))))

(defun compile-pattern-match
    (state context subject-core subject-type subject-value pattern bindings
     on-fail-core on-fail-type fail-depth result-type-value result-type-term
     success-fn &optional (multiplicity :default))
  (cond
    ((surface-variable-pattern-p pattern)
     (let* ((name (surface-variable-pattern-name pattern))
            (span (surface-variable-pattern-span pattern)))
       (ensure-unique-match-binding name bindings pattern)
       (record-semantic-occurrence
        state :name name :span span
        :target-kind :local :target-id name
        :type subject-type
        :multiplicity multiplicity
        :definition-path *diagnostic-path*
        :definition-span span
        :details (if *pattern-binding-as-parameter-p*
                     (list :parameter-p t)
                     (list :local-binding-p t))
        :context context)
       (let ((binding (make-pattern-binding
                       :name name
                       :type subject-type
                       :core subject-core
                       :multiplicity multiplicity
                       :span span)))
         (funcall success-fn context (cons binding bindings)
                  nil result-type-value))))
    ((surface-wildcard-pattern-p pattern)
     (funcall success-fn context bindings nil result-type-value))
    ((surface-named-pattern-p pattern)
     (let* ((name (surface-named-pattern-name pattern))
            (span (surface-named-pattern-span pattern)))
       (ensure-unique-match-binding name bindings pattern)
       (record-semantic-occurrence
        state :name name
        :span (prefix-span span (length name))
        :target-kind :local :target-id name
        :type subject-type
        :multiplicity multiplicity
        :definition-path *diagnostic-path*
        :definition-span (prefix-span span (length name))
        :details (if *pattern-binding-as-parameter-p*
                     (list :parameter-p t)
                     (list :local-binding-p t))
        :context context)
       (let ((binding (make-pattern-binding
                       :name name
                       :type subject-type
                       :core subject-core
                       :multiplicity multiplicity
                       :span (prefix-span span (length name)))))
         (compile-pattern-match
          state context subject-core subject-type subject-value
          (surface-named-pattern-pattern pattern)
          (cons binding bindings)
          on-fail-core on-fail-type fail-depth
          result-type-value result-type-term success-fn
          multiplicity))))
    ((surface-record-pattern-p pattern)
     (let* ((record-type (pattern-record-type pattern subject-type))
            (fields (core-record-type-fields
                     (sem-record-type-term record-type)))
            (items nil))
       (dolist (entry (surface-record-pattern-entries pattern))
         (let* ((key (surface-record-pattern-entry-key entry))
                (index (position key fields
                                 :key #'core-field-name
                                 :test #'equal)))
           (unless index
             (elaborate-fail :missing-field
                             (format nil "record type has no field ~S" key)
                             entry
                             :actual subject-type
                             :details (list :field key)))
           (multiple-value-bind (field-type field-value)
               (pattern-record-field-info record-type subject-value key)
             (let ((field-multiplicity
                     (core-field-multiplicity (nth index fields))))
               (record-semantic-occurrence
                state :name key
                :span (prefix-span (surface-span entry) (length key))
                :target-kind :field :target-id key
                :type field-type
                :multiplicity field-multiplicity
                :context context)
               (push (list (surface-record-pattern-entry-pattern entry)
                           (make-core-projection
                            :object subject-core
                            :key key
                            :span (surface-span entry))
                           field-type
                           field-value
                           field-multiplicity)
                     items)))))
       (compile-pattern-items
        state context (nreverse items) bindings
        on-fail-core on-fail-type fail-depth
        result-type-value result-type-term success-fn)))
    ((surface-open-pattern-p pattern)
     (let* ((record-type (pattern-record-type pattern subject-type))
            (fields (core-record-type-fields
                     (sem-record-type-term record-type)))
            (bindings bindings)
            (whole-name (surface-open-pattern-name pattern)))
       (when whole-name
         (ensure-unique-match-binding whole-name bindings pattern)
         (let ((span (prefix-span (surface-open-pattern-span pattern)
                                  (length whole-name))))
           (record-semantic-occurrence
            state :name whole-name :span span
            :target-kind :local :target-id whole-name
            :type subject-type
            :multiplicity multiplicity
            :definition-path *diagnostic-path*
            :definition-span span
            :details (if *pattern-binding-as-parameter-p*
                         (list :parameter-p t)
                         (list :local-binding-p t))
            :context context))
         (push (make-pattern-binding
                :name whole-name
                :type subject-type
                :core subject-core
                :multiplicity multiplicity
                :span (surface-open-pattern-span pattern))
               bindings))
       (loop for field in fields
             do (let ((key (core-field-name field)))
                  (ensure-unique-match-binding key bindings pattern)
                  (multiple-value-bind (field-type field-value)
                      (pattern-record-field-info record-type subject-value key)
                    (declare (ignore field-value))
                    (push (make-pattern-binding
                           :name key
                           :type field-type
                           :core (make-core-projection
                                  :object subject-core
                                  :key key
                                  :span (or (core-field-span field)
                                            (surface-open-pattern-span pattern)))
                           :multiplicity
                           (core-field-multiplicity field)
                           :span (or (core-field-span field)
                                     (surface-open-pattern-span pattern)))
                          bindings))))
       (funcall success-fn context bindings nil result-type-value)))
    ((surface-list-pattern-p pattern)
     (compile-pattern-match
      state context subject-core subject-type subject-value
      (desugar-list-pattern pattern) bindings
      on-fail-core on-fail-type fail-depth
      result-type-value result-type-term success-fn multiplicity))
    ((or (surface-literal-pattern-p pattern)
         (surface-range-pattern-p pattern))
     (let* ((info (scalar-pattern-type-info subject-type))
            (depth (kernel-context-depth context))
            (span (surface-span pattern)))
       (validate-literal-or-range-pattern pattern info subject-type)
       (let ((then-core (funcall success-fn context bindings nil result-type-value)))
         (if (null on-fail-core)
             then-core
             (let ((shifted-fail (core-shift on-fail-core (- depth fail-depth) 0)))
               (build-literal-pattern-case
                state depth subject-core pattern info
                then-core shifted-fail result-type-value span))))))
    ((surface-or-pattern-p pattern)
     (validate-or-pattern-bindings pattern)
     (let ((alts (expand-pattern-or pattern))
           (depth (kernel-context-depth context)))
       (labels ((try-alts (remaining)
                  (if (= 1 (length remaining))
                      (compile-pattern-match
                       state context subject-core subject-type subject-value
                       (first remaining) bindings
                       on-fail-core on-fail-type fail-depth
                       result-type-value result-type-term success-fn multiplicity)
                      (let ((next-fail (try-alts (rest remaining))))
                        (compile-pattern-match
                         state context subject-core subject-type subject-value
                         (first remaining) bindings
                         next-fail result-type-value depth
                         result-type-value result-type-term success-fn multiplicity)))))
         (try-alts alts))))
    ((surface-constructor-pattern-p pattern)
     (compile-constructor-pattern
      state context subject-core subject-type subject-value pattern bindings
      on-fail-core on-fail-type fail-depth
      result-type-value result-type-term success-fn))
    (t
     (elaborate-fail :unsupported-syntax
                     "unsupported pattern form" pattern))))

(defun unwrap-pattern-named (pattern)
  (if (surface-named-pattern-p pattern)
      (unwrap-pattern-named (surface-named-pattern-pattern pattern))
      pattern))

(defun pattern-irrefutable-p (pattern)
  (cond
    ((surface-variable-pattern-p pattern) t)
    ((surface-wildcard-pattern-p pattern) t)
    ((surface-open-pattern-p pattern) t)
    ((surface-named-pattern-p pattern)
     (pattern-irrefutable-p (surface-named-pattern-pattern pattern)))
    ((surface-record-pattern-p pattern)
     (every (lambda (entry)
              (pattern-irrefutable-p
               (surface-record-pattern-entry-pattern entry)))
            (surface-record-pattern-entries pattern)))
    (t nil)))

(defun semantic-neutral-var-level (value)
  (let ((value (force-semantic-value value)))
    (when (and (sem-neutral-p value)
               (null (sem-neutral-spine value))
               (eq (sem-neutral-head-kind (sem-neutral-head value)) :var))
      (sem-neutral-head-value (sem-neutral-head value)))))

(defun semantic-empty-type-p (value)
  (let ((value (unwrap-semantic-newtype
                (force-semantic-value value))))
    (and (sem-choice-type-p value)
         (null (sem-choice-constructor-specs value)))))

(defun coverage-irrefutable-row-p (row)
  (every #'pattern-irrefutable-p row))

(defun coverage-strip-first-pattern (rows)
  (mapcar #'rest rows))

(defun coverage-all-first-irrefutable-p (matrix)
  (every (lambda (row)
           (pattern-irrefutable-p (unwrap-pattern-named (first row))))
         matrix))

(defun coverage-specialize-constructor
    (matrix constructor-name runtime-count proof-count span)
  (let ((wildcard (make-surface-wildcard-pattern :span span))
        (total-count (+ runtime-count proof-count))
        (result nil))
    (dolist (row matrix)
      (let* ((first-pattern (unwrap-pattern-named (first row)))
             (rest-patterns (rest row)))
        (cond
          ((surface-constructor-pattern-p first-pattern)
           (let ((rargs (surface-constructor-pattern-arguments first-pattern))
                 (pargs (surface-constructor-pattern-proof-arguments first-pattern)))
             (when (and (string= constructor-name
                                 (surface-constructor-pattern-name first-pattern))
                        (= runtime-count (length rargs))
                        (or (null pargs) (= proof-count (length pargs))))
               (push (append
                      rargs
                      (or pargs
                          (make-list proof-count :initial-element wildcard))
                      rest-patterns)
                     result))))
          ((pattern-irrefutable-p first-pattern)
           (push (append (make-list total-count :initial-element wildcard)
                         rest-patterns)
                 result)))))
    (nreverse result)))

(defun coverage-specialize-record
    (matrix fields span)
  (let ((wildcard (make-surface-wildcard-pattern :span span))
        (result nil))
    (dolist (row matrix)
      (let* ((first-pattern (unwrap-pattern-named (first row)))
             (rest-patterns (rest row)))
        (cond
          ((surface-record-pattern-p first-pattern)
           (let ((entry-patterns
                   (mapcar
                    (lambda (field)
                      (let* ((key (core-field-name field))
                             (entry
                               (find key
                                     (surface-record-pattern-entries
                                      first-pattern)
                                     :key #'surface-record-pattern-entry-key
                                     :test #'equal)))
                        (if entry
                            (surface-record-pattern-entry-pattern entry)
                            wildcard)))
                    fields)))
             (push (append entry-patterns rest-patterns) result)))
          ((pattern-irrefutable-p first-pattern)
           (push (append (make-list (length fields)
                                    :initial-element wildcard)
                         rest-patterns)
                 result)))))
    (nreverse result)))

(defun coverage-choice-covered-p
    (state matrix first-type first-value rest-types rest-values next-level)
  (let* ((specs (sem-choice-constructor-specs first-type))
         (target-level (semantic-neutral-var-level first-value)))
    (if (null specs)
        t
        (every
         (lambda (spec)
           (let* ((runtime-types (eval-choice-payload-types first-type spec))
                  (runtime-count (length runtime-types))
                  (proof-count (core-constructor-spec-proof-arity spec))
                  (total-count (+ runtime-count proof-count))
                  (payloads
                    (loop for index from 0 below total-count
                          collect (make-sem-neutral-var
                                   (+ next-level index))))
                  (proof-types
                    (when (plusp proof-count)
                      (eval-choice-proof-types
                       first-type spec
                       (subseq payloads 0 runtime-count)
                       (subseq payloads runtime-count))))
                  (payload-types (append runtime-types proof-types))
                  (constructor-value
                    (make-sem-constructor
                     :owner first-type
                     :owner-term nil
                     :name (core-constructor-spec-name spec)
                     :unique-id (core-constructor-spec-unique-id spec)
                     :arguments payloads
                     :term nil
                     :span (core-constructor-spec-span spec)))
                  (refinements
                    (when (and (integerp target-level)
                               (>= target-level 0))
                      (list (cons target-level constructor-value))))
                  (refined-rest-types
                    (mapcar (lambda (type)
                              (apply-match-refinements type refinements))
                            rest-types))
                  (refined-rest-values
                    (mapcar (lambda (value)
                              (apply-match-refinements value refinements))
                            rest-values))
                  (specialized
                    (coverage-specialize-constructor
                     matrix
                     (core-constructor-spec-name spec)
                     runtime-count
                     proof-count
                     (core-constructor-spec-span spec))))
             (patterns-covered-p
              state
              (append (mapcar (lambda (type)
                               (apply-match-refinements type refinements))
                              payload-types)
                      refined-rest-types)
              (append payloads refined-rest-values)
              specialized
              (+ next-level total-count))))
         specs))))

(defun coverage-record-covered-p
    (state matrix first-type first-value rest-types rest-values next-level span)
  (let* ((fields (core-record-type-fields
                  (sem-record-type-term first-type)))
         (prior-values
           (record-field-projection-values
            first-value fields (length fields)))
         (field-types
           (loop for field in fields
                 for index from 0
                 collect (instantiate-record-field-type
                          first-type index
                          (subseq prior-values 0 index))))
         (specialized (coverage-specialize-record matrix fields span)))
    (patterns-covered-p
     state
     (append field-types rest-types)
     (append prior-values rest-values)
     specialized
     next-level)))

(defun coverage-specialize-acc (matrix)
  (let ((result nil))
    (dolist (row matrix)
      (let ((pattern (unwrap-pattern-named (first row))))
        (cond
          ((pattern-irrefutable-p pattern)
           (push (cons (make-surface-wildcard-pattern
                        :span (surface-span pattern))
                       (rest row))
                 result))
          ((surface-constructor-pattern-p pattern)
           (unless (string= (surface-constructor-pattern-name pattern)
                            *acc-intro-constructor-name*)
             (elaborate-fail
              :unknown-constructor
              "Acc type only has constructor AccIntro"
              pattern))
           (let ((arguments
                   (surface-constructor-pattern-arguments pattern)))
             (unless (= 1 (length arguments))
               (elaborate-fail
                :constructor-arity
                "AccIntro pattern expects one below argument"
                pattern))
             (push (cons (first arguments) (rest row)) result))))))
    (nreverse result)))

(defun coverage-acc-covered-p
    (state matrix first-type rest-types rest-values next-level span)
  (let* ((global-env (elaboration-state-global-env state))
         (domains (sem-acc-type-types first-type))
         (relation (sem-acc-type-relation first-type))
         (indices (sem-acc-type-indices first-type))
         (below-core (make-acc-below-type
                      state nil domains relation indices next-level span))
         (below-type (eval-core below-core
                                (kernel-env-for-depth next-level)
                                global-env))
         (below-value (make-sem-neutral-var next-level))
         (specialized (coverage-specialize-acc matrix)))
    (patterns-covered-p
     state
     (append (list below-type) rest-types)
     (append (list below-value) rest-values)
     specialized
     (1+ next-level))))

(defun apply-semantic-refinements (value refinements)
  (dolist (substitution refinements value)
    (setf value (kernel-subst-semantic value
                                       (car substitution)
                                       (cdr substitution)))))

(defun coverage-equal-covered-p
    (state matrix first-type rest-types rest-values next-level)
  (multiple-value-bind (status substitutions)
      (kernel-reversible-unify
       (sem-equal-type-type first-type)
       (sem-equal-type-left first-type)
       (sem-equal-type-right first-type))
    (cond
      ((eq status :impossible) t)
      ((eq status :unresolved) nil)
      (t
       (let ((specialized nil))
         (dolist (row matrix)
           (let ((pattern (unwrap-pattern-named (first row))))
             (cond
               ((pattern-irrefutable-p pattern)
                (push (rest row) specialized))
               ((and (surface-constructor-pattern-p pattern)
                     (string= (surface-constructor-pattern-name pattern)
                              *refl-constructor-name*)
                     (null (surface-constructor-pattern-arguments
                            pattern)))
                (push (rest row) specialized))
               ((surface-constructor-pattern-p pattern)
                (elaborate-fail
                 :unknown-constructor
                 "equality type only has constructor Refl"
                 pattern)))))
         (unless specialized
           (return-from coverage-equal-covered-p nil))
         (patterns-covered-p
          state
          (mapcar (lambda (type)
                    (apply-semantic-refinements type substitutions))
                  rest-types)
          (mapcar (lambda (value)
                    (apply-semantic-refinements value substitutions))
                  rest-values)
          (nreverse specialized)
          next-level))))))

(defun patterns-covered-p
    (state types values matrix next-level)
  (when (some #'semantic-empty-type-p types)
    (return-from patterns-covered-p t))
  (when (null matrix)
    (return-from patterns-covered-p nil))
  (when (null types)
    (return-from patterns-covered-p t))
  (when (some #'coverage-irrefutable-row-p matrix)
    (return-from patterns-covered-p t))
  (let* ((first-type (unwrap-semantic-newtype
                      (force-semantic-value (first types))))
         (first-value (first values))
         (rest-types (rest types))
         (rest-values (rest values)))
    (cond
      ((coverage-all-first-irrefutable-p matrix)
       (patterns-covered-p
        state rest-types rest-values
        (coverage-strip-first-pattern matrix)
        next-level))
      ((sem-equal-type-p first-type)
       (coverage-equal-covered-p
        state matrix first-type rest-types rest-values next-level))
      ((sem-choice-type-p first-type)
       (coverage-choice-covered-p
        state matrix first-type first-value
        rest-types rest-values next-level))
      ((sem-record-type-p first-type)
       (coverage-record-covered-p
        state matrix first-type first-value
        rest-types rest-values next-level nil))
      ((sem-acc-type-p first-type)
       (coverage-acc-covered-p
        state matrix first-type rest-types rest-values next-level nil))
      ((scalar-pattern-type-info first-type)
       (coverage-literal-covered-p
        state matrix first-type rest-types rest-values next-level))
      (t
       (coverage-family-covered-p
        state matrix first-type rest-types rest-values next-level)))))

(defun coverage-literal-covered-p
    (state matrix first-type rest-types rest-values next-level)
  (let* ((info (scalar-pattern-type-info first-type))
         (irrefutable-rest
           (loop for row in matrix
                 when (pattern-irrefutable-p (unwrap-pattern-named (first row)))
                   collect (rest row)))
         (default-covered-p
           (and irrefutable-rest
                (patterns-covered-p
                 state rest-types rest-values irrefutable-rest next-level))))
    (cond
      ;; String or non-orderable scalar: only covered if irrefutable rows cover rest-types
      ((null (getf info :lt-id))
       default-covered-p)
      ;; Single-column discrete scalar: merge intervals of all literal/range rows
      ((null rest-types)
       (or default-covered-p
           (let ((intervals nil))
             (dolist (row matrix)
               (let ((pat (unwrap-pattern-named (first row))))
                 (when (or (surface-literal-pattern-p pat)
                           (surface-range-pattern-p pat))
                   (let ((iv (scalar-pattern-interval pat info)))
                     (when iv (push iv intervals))))))
             (discrete-intervals-cover-domain-p intervals info))))
      ;; Multi-column discrete scalar: check each distinct literal/range group AND domain coverage
      (t
       (let ((intervals nil)
             (distinct-pats nil))
         (dolist (row matrix)
           (let ((pat (unwrap-pattern-named (first row))))
             (when (or (surface-literal-pattern-p pat)
                       (surface-range-pattern-p pat))
               (let ((iv (scalar-pattern-interval pat info)))
                 (when iv (push iv intervals)))
               (unless (find pat distinct-pats :test #'scalar-pattern-equal-p)
                 (push pat distinct-pats)))))
         (and (or default-covered-p
                  (discrete-intervals-cover-domain-p intervals info))
              (every (lambda (pat)
                       (let ((specialized
                               (loop for row in matrix
                                     for p = (unwrap-pattern-named (first row))
                                     when (or (pattern-irrefutable-p p)
                                              (scalar-pattern-equal-p p pat))
                                       collect (rest row))))
                         (patterns-covered-p
                          state rest-types rest-values specialized next-level)))
                     distinct-pats)))))))

(defun coverage-family-covered-p
    (state matrix first-type rest-types rest-values next-level)
  (let* ((global-env (elaboration-state-global-env state))
         (info (family-case-schemas global-env first-type)))
    (unless info
      (return-from coverage-family-covered-p nil))
    (let* ((candidates (family-case-all-candidates info))
           (names (mapcar (lambda (c) (core-constructor-spec-name (cdr c)))
                          candidates)))
      (dolist (row matrix)
        (let ((pat (unwrap-pattern-named (first row))))
          (when (and (surface-constructor-pattern-p pat)
                     (not (member (surface-constructor-pattern-name pat) names
                                  :test #'string=)))
            (elaborate-fail :unknown-constructor
                            (format nil "indexed family has no constructor ~S"
                                    (surface-constructor-pattern-name pat))
                            pat))))
      (if (null candidates)
          t
          (let ((all-ok t)
                (spine-args (core-family-info-spine-args info)))
            (dolist (candidate candidates)
              (let* ((spec (cdr candidate))
                     (name (core-constructor-spec-name spec))
                     (uid (core-constructor-spec-unique-id spec))
                     (plan (family-case-branch-plan info name uid next-level)))
                (multiple-value-bind (status context-substitutions all-substs index-values)
                    (family-case-unify-branch plan spine-args next-level)
                  (declare (ignore index-values))
                  (unless (eq status :impossible)
                    (let* ((runtime-types
                             (family-case-plan-payload-types plan all-substs))
                           (bc (length (core-family-branch-plan-index-binder-types plan)))
                           (runtime-count (length runtime-types))
                           (proof-count (core-constructor-spec-proof-arity spec))
                           (total-count (+ runtime-count proof-count))
                           (payloads
                             (loop for j from 0 below total-count
                                   collect (make-sem-neutral-var (+ next-level bc j))))
                           (proof-types
                             (when (plusp proof-count)
                               (let ((branch-choice
                                       (family-apply-substs
                                        (core-family-branch-plan-choice-type plan)
                                        all-substs)))
                                 (eval-choice-proof-types
                                  branch-choice spec
                                  (subseq payloads 0 runtime-count)
                                  (subseq payloads runtime-count)))))
                           (payload-types (append runtime-types proof-types))
                           (refined-rest-types
                             (mapcar (lambda (ty)
                                       (apply-match-refinements ty context-substitutions))
                                     rest-types))
                           (refined-rest-values
                             (mapcar (lambda (val)
                                       (apply-match-refinements val context-substitutions))
                                     rest-values))
                           (specialized
                             (coverage-specialize-constructor
                              matrix name runtime-count proof-count
                              (or (core-constructor-spec-span spec) nil))))
                      (unless (patterns-covered-p
                               state
                               (append payload-types refined-rest-types)
                               (append payloads refined-rest-values)
                               specialized
                               (+ next-level bc total-count))
                        (setf all-ok nil)))))))
            all-ok)))))

(defun branch-patterns-covered-p
    (state parameter-types parameter-values pattern-rows next-level)
  (let ((expanded-rows (mapcan #'expand-pattern-row-or pattern-rows)))
    (patterns-covered-p state parameter-types parameter-values
                        expanded-rows next-level)))

(defun format-constructor-pattern-witness (spec runtime-patterns)
  (let ((name (core-constructor-spec-name spec)))
    (if (null runtime-patterns)
        (format nil "@~A" name)
        (format nil "@~A(~{~A~^, ~})" name runtime-patterns))))

(defun format-record-pattern-witness (fields field-patterns)
  (if (every (lambda (pat) (string= pat "_")) field-patterns)
      "_"
      (let ((entries
              (loop for field in fields
                    for pat in field-patterns
                    unless (string= pat "_")
                      collect (format nil "~A = ~A"
                                      pat (core-field-name field)))))
        (format nil "@{ ~{~A~^, ~} }" entries))))

(defun missing-pattern-matrix
    (state types values matrix next-level &optional (limit 32) expand-empty-p)
  (when (<= limit 0)
    (return-from missing-pattern-matrix nil))
  (when (some #'semantic-empty-type-p types)
    (return-from missing-pattern-matrix nil))
  (when (null types)
    (return-from missing-pattern-matrix (if (null matrix) (list nil) nil)))
  (when (some #'coverage-irrefutable-row-p matrix)
    (return-from missing-pattern-matrix nil))
  (when (null matrix)
    (when expand-empty-p
      (let ((first-type (unwrap-semantic-newtype
                         (force-semantic-value (first types)))))
        (when (and (sem-choice-type-p first-type)
                   (sem-choice-constructor-specs first-type))
          (let ((tail (make-list (1- (length types)) :initial-element "_")))
            (return-from missing-pattern-matrix
              (loop for spec in (sem-choice-constructor-specs first-type)
                    for idx from 0 below limit
                    for cname = (core-constructor-spec-name spec)
                    for arity = (length (eval-choice-payload-types first-type spec))
                    for pat = (if (zerop arity)
                                  (format nil "@~A" cname)
                                  (format nil "@~A(~{~A~^, ~})"
                                          cname
                                          (make-list arity :initial-element "_")))
                    collect (cons pat tail)))))))
    (return-from missing-pattern-matrix
      (list (make-list (length types) :initial-element "_"))))
  (let* ((first-type (unwrap-semantic-newtype
                      (force-semantic-value (first types))))
         (first-value (first values))
         (rest-types (rest types))
         (rest-values (rest values)))
    (cond
      ((coverage-all-first-irrefutable-p matrix)
       (mapcar (lambda (row) (cons "_" row))
               (missing-pattern-matrix
                state rest-types rest-values
                (coverage-strip-first-pattern matrix)
                next-level limit)))
      ((sem-equal-type-p first-type)
       (multiple-value-bind (status substitutions)
           (kernel-reversible-unify
            (sem-equal-type-type first-type)
            (sem-equal-type-left first-type)
            (sem-equal-type-right first-type))
         (cond
           ((eq status :impossible) nil)
           ((eq status :unresolved)
            (list (make-list (length types) :initial-element "_")))
           (t
            (let ((specialized nil))
              (dolist (row matrix)
                (let ((pattern (unwrap-pattern-named (first row))))
                  (when (or (pattern-irrefutable-p pattern)
                            (and (surface-constructor-pattern-p pattern)
                                 (string= (surface-constructor-pattern-name pattern)
                                          *refl-constructor-name*)
                                 (null (surface-constructor-pattern-arguments
                                        pattern))))
                    (push (rest row) specialized))))
              (let ((sub
                      (missing-pattern-matrix
                       state
                       (mapcar (lambda (ty)
                                 (apply-semantic-refinements ty substitutions))
                               rest-types)
                       (mapcar (lambda (val)
                                 (apply-semantic-refinements val substitutions))
                               rest-values)
                       (nreverse specialized)
                       next-level limit)))
                (mapcar (lambda (r) (cons "@Refl" r)) sub)))))))
      ((sem-choice-type-p first-type)
       (let* ((specs (sem-choice-constructor-specs first-type))
              (target-level (semantic-neutral-var-level first-value))
              (witnesses nil))
         (dolist (spec specs (nreverse witnesses))
           (when (>= (length witnesses) limit)
             (return (nreverse witnesses)))
           (let* ((runtime-types (eval-choice-payload-types first-type spec))
                  (runtime-count (length runtime-types))
                  (proof-count (core-constructor-spec-proof-arity spec))
                  (total-count (+ runtime-count proof-count))
                  (payloads
                    (loop for index from 0 below total-count
                          collect (make-sem-neutral-var
                                   (+ next-level index))))
                  (proof-types
                    (when (plusp proof-count)
                      (eval-choice-proof-types
                       first-type spec
                       (subseq payloads 0 runtime-count)
                       (subseq payloads runtime-count))))
                  (payload-types (append runtime-types proof-types))
                  (constructor-value
                    (make-sem-constructor
                     :owner first-type
                     :owner-term nil
                     :name (core-constructor-spec-name spec)
                     :unique-id (core-constructor-spec-unique-id spec)
                     :arguments payloads
                     :term nil
                     :span (core-constructor-spec-span spec)))
                  (refinements
                    (when (and (integerp target-level)
                               (>= target-level 0))
                      (list (cons target-level constructor-value))))
                  (refined-rest-types
                    (mapcar (lambda (ty)
                              (apply-match-refinements ty refinements))
                            rest-types))
                  (refined-rest-values
                    (mapcar (lambda (val)
                              (apply-match-refinements val refinements))
                            rest-values))
                  (specialized
                    (coverage-specialize-constructor
                     matrix
                     (core-constructor-spec-name spec)
                     runtime-count
                     proof-count
                     (core-constructor-spec-span spec)))
                  (sub
                    (missing-pattern-matrix
                     state
                     (append (mapcar (lambda (ty)
                                       (apply-match-refinements ty refinements))
                                     payload-types)
                             refined-rest-types)
                     (append payloads refined-rest-values)
                     specialized
                     (+ next-level total-count)
                     (- limit (length witnesses)))))
             (dolist (row sub)
               (let ((runtime-pats (subseq row 0 runtime-count))
                     (rest-pats (nthcdr total-count row)))
                 (push (cons (format-constructor-pattern-witness
                              spec runtime-pats)
                             rest-pats)
                       witnesses)))))))
      ((sem-record-type-p first-type)
       (let* ((fields (core-record-type-fields
                       (sem-record-type-term first-type)))
              (field-count (length fields))
              (prior-values
                (record-field-projection-values
                 first-value fields field-count))
              (field-types
                (loop for field in fields
                      for index from 0
                      collect (instantiate-record-field-type
                               first-type index
                               (subseq prior-values 0 index))))
              (specialized (coverage-specialize-record matrix fields nil))
              (sub (missing-pattern-matrix
                    state
                    (append field-types rest-types)
                    (append prior-values rest-values)
                    specialized
                    next-level limit)))
         (mapcar (lambda (row)
                   (cons (format-record-pattern-witness
                          fields (subseq row 0 field-count))
                         (nthcdr field-count row)))
                 sub)))
      ((sem-acc-type-p first-type)
       (let* ((global-env (elaboration-state-global-env state))
              (domains (sem-acc-type-types first-type))
              (relation (sem-acc-type-relation first-type))
              (indices (sem-acc-type-indices first-type))
              (below-core (make-acc-below-type
                           state nil domains relation indices next-level nil))
              (below-type (eval-core below-core
                                     (kernel-env-for-depth next-level)
                                     global-env))
              (below-value (make-sem-neutral-var next-level))
              (specialized (coverage-specialize-acc matrix))
              (sub (missing-pattern-matrix
                    state
                    (append (list below-type) rest-types)
                    (append (list below-value) rest-values)
                    specialized
                    (1+ next-level) limit)))
         (mapcar (lambda (row)
                   (cons (format nil "@AccIntro(~A)" (first row))
                         (rest row)))
                 sub)))
      (t
       (let* ((global-env (elaboration-state-global-env state))
              (info (family-case-schemas global-env first-type)))
         (if (null info)
             (list (make-list (length types) :initial-element "_"))
             (let ((candidates (family-case-all-candidates info))
                   (spine-args (core-family-info-spine-args info))
                   (witnesses nil))
               (dolist (candidate candidates (nreverse witnesses))
                 (when (>= (length witnesses) limit)
                   (return (nreverse witnesses)))
                 (let* ((spec (cdr candidate))
                        (name (core-constructor-spec-name spec))
                        (uid (core-constructor-spec-unique-id spec))
                        (plan (family-case-branch-plan info name uid next-level)))
                   (multiple-value-bind (status context-substitutions all-substs index-values)
                       (family-case-unify-branch plan spine-args next-level)
                     (declare (ignore index-values))
                     (unless (eq status :impossible)
                       (let* ((runtime-types
                                (family-case-plan-payload-types plan all-substs))
                              (bc (length (core-family-branch-plan-index-binder-types plan)))
                              (runtime-count (length runtime-types))
                              (proof-count (core-constructor-spec-proof-arity spec))
                              (total-count (+ runtime-count proof-count))
                              (payloads
                                (loop for j from 0 below total-count
                                      collect (make-sem-neutral-var (+ next-level bc j))))
                              (proof-types
                                (when (plusp proof-count)
                                  (let ((branch-choice
                                          (family-apply-substs
                                           (core-family-branch-plan-choice-type plan)
                                           all-substs)))
                                    (eval-choice-proof-types
                                     branch-choice spec
                                     (subseq payloads 0 runtime-count)
                                     (subseq payloads runtime-count)))))
                              (payload-types (append runtime-types proof-types))
                              (refined-rest-types
                                (mapcar (lambda (ty)
                                          (apply-match-refinements ty context-substitutions))
                                        rest-types))
                              (refined-rest-values
                                (mapcar (lambda (val)
                                          (apply-match-refinements val context-substitutions))
                                        rest-values))
                              (specialized
                                (coverage-specialize-constructor
                                 matrix name runtime-count proof-count
                                 (or (core-constructor-spec-span spec) nil)))
                              (sub
                                (missing-pattern-matrix
                                 state
                                 (append payload-types refined-rest-types)
                                 (append payloads refined-rest-values)
                                 specialized
                                 (+ next-level bc total-count)
                                 (- limit (length witnesses)))))
                         (dolist (row sub)
                           (let ((runtime-pats (subseq row 0 runtime-count))
                                 (rest-pats (nthcdr total-count row)))
                             (push (cons (format-constructor-pattern-witness
                                          spec runtime-pats)
                                         rest-pats)
                                   witnesses)))))))))))))))

(defun format-missing-pattern-row (row)
  (if (= 1 (length row))
      (first row)
      (format nil "(~{~A~^, ~})" row)))

(defun missing-branch-pattern-strings
    (state types values matrix next-level &optional (limit 32))
  (handler-case
      (let ((expanded (mapcan #'expand-pattern-row-or matrix)))
        (mapcar #'format-missing-pattern-row
                (missing-pattern-matrix
                 state types values expanded next-level limit (null expanded))))
    (error () nil)))

(defun missing-pattern-strings-for-pattern (state context pattern subject-type)
  (let ((subject-value (make-sem-neutral-var (kernel-context-depth context))))
    (missing-branch-pattern-strings
     state
     (list subject-type)
     (list subject-value)
     (list (list pattern))
     (1+ (kernel-context-depth context)))))

(defun pattern-exhaustive-p (state context pattern subject-type)
  (let* ((expanded (expand-pattern-or pattern))
         (global-env (elaboration-state-global-env state)))
    (when (and (some #'pattern-contains-constructor-p expanded)
               (not (or (kernel-resolve-choice-value global-env subject-type)
                        (family-case-schemas global-env subject-type))))
      (elaborate-fail :not-a-choice
                      "constructor pattern requires a choice type"
                      pattern
                      :actual subject-type))
    (let ((subject-value
            (make-sem-neutral-var (kernel-context-depth context))))
      (patterns-covered-p
       state
       (list subject-type)
       (list subject-value)
       (mapcar #'list expanded)
       (1+ (kernel-context-depth context))))))

;;; Branch-matrix decision tree compiler

(defstruct branch-column
  core
  type
  value
  (multiplicity :default))

(defstruct branch-row
  patterns
  bindings
  branch)

(defstruct branch-pattern-info
  bindings
  kind
  pattern)

(defun branch-pattern-decompose (pattern subject-core subject-type
                                   &optional (multiplicity :default))
  (cond
    ((surface-variable-pattern-p pattern)
     (make-branch-pattern-info
      :bindings
      (list (make-pattern-binding
             :name (surface-variable-pattern-name pattern)
             :type subject-type
             :core subject-core
             :multiplicity multiplicity
             :span (surface-variable-pattern-span pattern)))
      :kind :irrefutable
      :pattern pattern))
    ((surface-wildcard-pattern-p pattern)
     (make-branch-pattern-info
      :bindings nil :kind :irrefutable :pattern pattern))
    ((surface-open-pattern-p pattern)
     (make-branch-pattern-info
      :bindings
      (let ((name (surface-open-pattern-name pattern)))
        (when name
          (list (make-pattern-binding
                 :name name
                 :type subject-type
                 :core subject-core
                 :multiplicity multiplicity
                 :span (surface-open-pattern-span pattern)))))
      :kind :open
      :pattern pattern))
    ((surface-named-pattern-p pattern)
     (let* ((name (surface-named-pattern-name pattern))
            (span (surface-named-pattern-span pattern))
            (inner (branch-pattern-decompose
                    (surface-named-pattern-pattern pattern)
                    subject-core subject-type multiplicity)))
       (make-branch-pattern-info
        :bindings
        (cons (make-pattern-binding
               :name name
               :type subject-type
               :core subject-core
               :multiplicity multiplicity
               :span (prefix-span span (length name)))
              (branch-pattern-info-bindings inner))
        :kind (branch-pattern-info-kind inner)
        :pattern (branch-pattern-info-pattern inner))))
    ((surface-record-pattern-p pattern)
     (make-branch-pattern-info
      :bindings nil :kind :record :pattern pattern))
    ((surface-constructor-pattern-p pattern)
     (make-branch-pattern-info
      :bindings nil :kind :constructor :pattern pattern))
    ((surface-literal-pattern-p pattern)
     (make-branch-pattern-info
      :bindings nil :kind :literal :pattern pattern))
    ((surface-range-pattern-p pattern)
     (make-branch-pattern-info
      :bindings nil :kind :range :pattern pattern))
    (t
     (elaborate-fail :unsupported-syntax
                     "unsupported pattern form" pattern))))

(defun merge-row-bindings (bindings additions pattern)
  (let ((seen (mapcar #'pattern-binding-name bindings))
        (result bindings))
    (dolist (addition additions result)
      (let ((name (pattern-binding-name addition)))
        (when (member name seen :test #'string=)
          (elaborate-fail :duplicate-binding
                          (format nil "duplicate pattern binding ~S" name)
                          pattern
                          :details (list :name name)))
        (push name seen)
        (setf result (append result (list addition)))))))

(defun project-record-field-value (value field)
  (project-semantic-record value (core-field-name field)))

(defun refine-pattern-binding-for-branch
    (binding shift refinements)
  (make-pattern-binding
   :name (pattern-binding-name binding)
   :type (apply-match-refinements (pattern-binding-type binding)
                                  refinements)
   :core (if (zerop shift)
             (pattern-binding-core binding)
             (core-shift (pattern-binding-core binding) shift 0))
   :multiplicity (pattern-binding-multiplicity binding)
   :span (pattern-binding-span binding)))

(defun shift-refine-column (column shift refinements)
  (make-branch-column
   :core (if (zerop shift)
             (branch-column-core column)
             (core-shift (branch-column-core column) shift 0))
   :type (apply-match-refinements (branch-column-type column)
                                  refinements)
   :value (apply-match-refinements (branch-column-value column)
                                   refinements)
   :multiplicity (branch-column-multiplicity column)))

(defun branch-constructor-pattern-matches-p (pattern spec)
  (and (surface-constructor-pattern-p pattern)
       (string= (surface-constructor-pattern-name pattern)
                (core-constructor-spec-name spec))))

(defun record-branch-row-bindings (state row context)
  (let ((outer (surface-span (branch-row-branch row)))
        (*pattern-binding-as-parameter-p* t))
    (dolist (binding (branch-row-bindings row))
      (when (span-contained-p (pattern-binding-span binding) outer)
        (record-pattern-binding state binding context)))))

(defun branch-compile-leaft-row
    (state context row result-type-value)
  (when (branch-impossible-body-p (branch-row-branch row))
    (elaborate-fail :invalid-impossible
                    "impossible branch is reachable"
                    (branch-row-branch row)))
  (let* ((bindings (branch-row-bindings row))
         (leaf-depth (kernel-context-depth context))
         (body-context (extend-match-context state context bindings))
         (raw-body
           (let ((branch (branch-row-branch row)))
             (record-branch-row-bindings state row body-context)
             (if (member branch *branch-compile-threaded-branches* :test #'eq)
                 (elaborate-threaded-body-check
                  state body-context
                  (surface-lambda-body branch)
                  result-type-value)
                 (elaborate-check state body-context
                                  (surface-lambda-body branch)
                                  result-type-value))))
         (wrapped-body (wrap-match-bindings raw-body bindings leaf-depth)))
    wrapped-body))

(defun branch-impossible-body-p (branch)
  (surface-impossible-p (surface-lambda-body branch)))

(defun apply-context-refinements (context refinements)
  (let ((current context))
    (dolist (substitution refinements current)
      (setf current
            (kernel-refine-context current
                                   (car substitution)
                                   (cdr substitution))))))

(defun refine-value-with-refinements (value refinements)
  (dolist (substitution refinements value)
    (setf value
          (kernel-subst-semantic value
                                 (car substitution)
                                 (cdr substitution)))))

(defun refine-column-with-refinements (column refinements)
  (make-branch-column
   :core (branch-column-core column)
   :type (refine-value-with-refinements
          (branch-column-type column) refinements)
   :value (refine-value-with-refinements
           (branch-column-value column) refinements)
   :multiplicity (branch-column-multiplicity column)))

(defun refine-binding-with-refinements (binding refinements)
  (make-pattern-binding
   :name (pattern-binding-name binding)
   :type (refine-value-with-refinements
          (pattern-binding-type binding) refinements)
   :core (pattern-binding-core binding)
   :multiplicity (pattern-binding-multiplicity binding)
   :span (pattern-binding-span binding)))

(defun compile-branch-equal-column
    (state context column rest-columns rows result-type-value span)
  (let* ((equality-type (force-semantic-value (branch-column-type column)))
         (subject-core (branch-column-core column))
         (subject-type (branch-column-type column))
         (depth (kernel-context-depth context))
         (rows-info
           (mapcar
            (lambda (row)
              (let ((info
                      (branch-pattern-decompose
                       (first (branch-row-patterns row))
                       subject-core subject-type
                       (branch-column-multiplicity column))))
                (when (eq (branch-pattern-info-kind info) :constructor)
                  (let ((pattern (branch-pattern-info-pattern info)))
                    (unless (and (string=
                                  (surface-constructor-pattern-name pattern)
                                  *refl-constructor-name*)
                                 (null
                                  (surface-constructor-pattern-arguments
                                   pattern)))
                      (elaborate-fail
                       :unknown-constructor
                       (format nil
                               "equality type only has constructor Refl")
                       pattern))))
                (cons row info)))
            rows)))
    (multiple-value-bind (status substitutions)
        (kernel-reversible-unify
         (sem-equal-type-type equality-type)
         (sem-equal-type-left equality-type)
         (sem-equal-type-right equality-type)
         :variable-types (kernel-context-variable-types context))
      (let* ((result-term (readback-value result-type-value depth))
             (motive (make-case-motive
                      subject-core subject-type result-term depth span))
             (scrutinee-type-term
               (readback-value equality-type depth)))
        (cond
          ((eq status :impossible)
           (make-core-case
            :scrutinee subject-core
            :scrutinee-type scrutinee-type-term
            :result-type result-term
            :motive motive
            :alternatives nil
            :span span))
          ((eq status :unresolved)
           (elaborate-fail
            :cannot-refine-equality
            "Refl pattern requires reversible index refinement"
            nil
            :span span))
          (t
           (let* ((refined-context
                    (apply-context-refinements context substitutions))
                  (refined-rest-columns
                    (mapcar (lambda (rest-column)
                              (refine-column-with-refinements
                               rest-column substitutions))
                            rest-columns))
                  (refined-result-type
                    (refine-value-with-refinements
                     result-type-value substitutions))
                  (specialized-rows nil))
             (dolist (entry rows-info)
               (let* ((row (car entry))
                      (info (cdr entry))
                      (kind (branch-pattern-info-kind info))
                      (bindings
                        (mapcar (lambda (binding)
                                  (refine-binding-with-refinements
                                   binding substitutions))
                                (merge-row-bindings
                                 (branch-row-bindings row)
                                 (branch-pattern-info-bindings info)
                                 (first (branch-row-patterns row))))))
                 (when (or (eq kind :irrefutable)
                           (eq kind :constructor))
                   (push (make-branch-row
                          :patterns (rest (branch-row-patterns row))
                          :bindings bindings
                          :branch (branch-row-branch row))
                         specialized-rows))))
             (let* ((ordered-rows (nreverse specialized-rows))
                    (alternatives
                      (if (null ordered-rows)
                          nil
                          (list
                           (make-core-case-alternative
                            :constructor-name *refl-constructor-name*
                            :constructor-unique-id
                            *refl-constructor-unique-id*
                            :binders nil
                            :body (compile-branch-matrix
                                   state refined-context
                                   refined-rest-columns ordered-rows
                                   refined-result-type span)
                            :span span)))))
               (make-core-case
                :scrutinee subject-core
                :scrutinee-type scrutinee-type-term
                :result-type result-term
                :motive motive
                :alternatives alternatives
                :span span)))))))))

(defun compile-branch-choice-column
    (state context column rest-columns rows infos result-type-value span)
  (declare (ignore infos))
  (let* ((global-env (elaboration-state-global-env state))
         (forced-type (unwrap-semantic-newtype
                       (force-semantic-value (branch-column-type column))))
         (choice-type (kernel-resolve-choice-value global-env forced-type)))
    (unless choice-type
      (elaborate-fail :not-a-choice
                      "constructor pattern requires a choice type"
                      nil
                      :span span
                      :actual forced-type))
    (let* ((specs (sem-choice-constructor-specs choice-type))
           (depth (kernel-context-depth context))
           (subject-core (branch-column-core column))
           (subject-type (branch-column-type column))
           (target-level
             (when (core-var-p subject-core)
               (- depth 1 (core-var-index subject-core))))
           (alternatives nil))
      (dolist (row rows)
        (let* ((pattern (first (branch-row-patterns row)))
               (info (branch-pattern-decompose
                      pattern subject-core subject-type
                      (branch-column-multiplicity column)))
               (kind (branch-pattern-info-kind info)))
          (cond
            ((member kind '(:record :open))
             (elaborate-fail
              :not-a-record
              "record pattern requires a combination type"
              pattern
              :span (or (surface-span pattern) span)
              :actual subject-type))
            ((eq kind :constructor)
             (let* ((constructor-pattern (branch-pattern-info-pattern info))
                    (name (surface-constructor-pattern-name constructor-pattern))
                    (spec (find name specs
                                :key #'core-constructor-spec-name
                                :test #'string=)))
               (unless spec
                 (if (and (null specs)
                          (branch-impossible-body-p (branch-row-branch row)))
                     nil
                     (elaborate-fail
                      :unknown-constructor
                      (format nil "choice has no constructor ~S" name)
                      constructor-pattern)))
               (when spec
                 (let ((payload-types
                         (eval-choice-payload-types choice-type spec)))
                   (pattern-constructor-all-arguments
                    constructor-pattern spec (surface-span constructor-pattern))
                   (record-semantic-occurrence
                    state :name name
                    :span (pattern-constructor-name-span constructor-pattern)
                    :target-kind :constructor
                    :target-id (core-constructor-spec-unique-id spec)
                    :type (constructor-callable-type
                           state context choice-type spec payload-types)
                    :context context))))))))
      (dolist (spec specs)
        (let* ((runtime-types (eval-choice-payload-types choice-type spec))
               (runtime-count (length runtime-types))
               (proof-binders (core-constructor-spec-proof-binders spec))
               (proof-count (length proof-binders))
               (payload-count (+ runtime-count proof-count))
               (payload-values
                 (loop for index from 0 below payload-count
                       collect (make-sem-neutral-var (+ depth index))))
               (runtime-binders
                 (loop for index from 0 below runtime-count
                       for payload-type in runtime-types
                       for payload-mult =
                         (effective-constructor-payload-multiplicity
                          payload-type
                          (core-constructor-payload-multiplicity
                           spec index))
                       collect (make-core-binder
                                :name (format nil "$branch-payload~D" index)
                                :type (readback-value payload-type (+ depth index))
                                :multiplicity (if (mc-erased-type-p payload-type)
                                                  :erased
                                                  payload-mult)
                                :visibility :explicit
                                :span span)))
               (extended-context context)
               (proof-types nil)
               (proof-core-binders nil))
          (loop for binder in runtime-binders
                for payload-type in runtime-types
                do (setf extended-context
                         (kernel-context-extend
                          extended-context
                          (core-binder-name binder)
                          payload-type
                          :multiplicity (core-binder-multiplicity binder)
                          :visibility (core-binder-visibility binder)
                          :span (core-binder-span binder))))
          (when proof-binders
            (let* ((runtime-neutrals (subseq payload-values 0 runtime-count))
                   (choice-global-env (sem-choice-type-global-env choice-type))
                   (proof-env (semantic-env-extend
                               (sem-choice-type-env choice-type)
                               runtime-neutrals)))
              (loop for pb in proof-binders
                    for j from 0
                    do (let* ((pty (force-semantic-value
                                    (eval-core (core-binder-type pb)
                                               proof-env choice-global-env)))
                              (b (make-core-binder
                                  :name (format nil "$branch-proof~D" j)
                                  :type (readback-value
                                         pty (+ depth runtime-count j))
                                  :multiplicity :erased
                                  :visibility :explicit
                                  :span span)))
                         (push pty proof-types)
                         (push b proof-core-binders)
                         (setf extended-context
                               (kernel-context-extend
                                extended-context (core-binder-name b) pty
                                :multiplicity :erased
                                :visibility :explicit
                                :span span))
                         (setf proof-env
                               (semantic-env-extend
                                proof-env
                                (list (nth (+ runtime-count j) payload-values))))))
              (setf proof-types (nreverse proof-types)
                    proof-core-binders (nreverse proof-core-binders))))
          (let* ((binders (append runtime-binders proof-core-binders))
                 (payload-types (append runtime-types proof-types))
                 (constructor-value
                   (make-sem-constructor
                    :owner choice-type
                    :owner-term
                    (handler-case
                        (readback-value choice-type depth)
                      (core-eval-error ()
                        (make-core-global :id "<choice>")))
                    :name (core-constructor-spec-name spec)
                    :unique-id (core-constructor-spec-unique-id spec)
                    :arguments payload-values
                    :term nil
                    :span span))
                 (refinements
                   (when (and (integerp target-level)
                              (>= target-level 0))
                     (list (cons target-level constructor-value))))
                 (refined-context
                   (if refinements
                       (kernel-refine-context
                        extended-context target-level constructor-value)
                       extended-context))
                 (payload-columns
                   (loop for index from 0 below payload-count
                         for payload-type in payload-types
                         for payload-value in payload-values
                         collect (make-branch-column
                                  :core (make-core-var
                                         :index (- payload-count 1 index)
                                         :span span)
                                  :type (apply-match-refinements
                                         payload-type refinements)
                                  :value payload-value
                                  :multiplicity
                                  (if (>= index runtime-count)
                                      :erased
                                      (effective-constructor-payload-multiplicity
                                       payload-type
                                       (core-constructor-payload-multiplicity
                                        spec index))))))
                 (new-rest-columns
                   (mapcar (lambda (rest-column)
                             (shift-refine-column
                              rest-column payload-count refinements))
                           rest-columns))
                 (refined-result-type
                   (apply-match-refinements result-type-value refinements))
                 (specialized-rows nil))
            (dolist (row rows)
              (let* ((pattern (first (branch-row-patterns row)))
                     (info (branch-pattern-decompose
                            pattern subject-core subject-type
                            (branch-column-multiplicity column)))
                     (kind (branch-pattern-info-kind info))
                     (shifted-info-bindings
                       (mapcar (lambda (binding)
                                 (refine-pattern-binding-for-branch
                                  binding payload-count refinements))
                               (branch-pattern-info-bindings info)))
                     (shifted-row-bindings
                       (mapcar (lambda (binding)
                                 (refine-pattern-binding-for-branch
                                  binding payload-count refinements))
                               (branch-row-bindings row)))
                     (row-branch (branch-row-branch row)))
                (cond
                  ((and (eq kind :constructor)
                        (branch-constructor-pattern-matches-p
                         (branch-pattern-info-pattern info) spec))
                   (let* ((constructor-pattern
                            (branch-pattern-info-pattern info))
                          (arguments
                            (pattern-constructor-all-arguments
                             constructor-pattern spec span)))
                     (let ((bindings
                             (merge-row-bindings
                              shifted-row-bindings
                              shifted-info-bindings
                              pattern)))
                       (push
                        (make-branch-row
                         :patterns
                         (append arguments
                                 (rest (branch-row-patterns row)))
                         :bindings bindings
                         :branch row-branch)
                        specialized-rows))))
                  ((eq kind :irrefutable)
                   (let ((bindings
                           (merge-row-bindings
                            shifted-row-bindings
                            shifted-info-bindings
                            pattern)))
                     (push
                      (make-branch-row
                       :patterns
                       (append
                        (make-list payload-count
                                   :initial-element
                                   (make-surface-wildcard-pattern
                                    :span span))
                        (rest (branch-row-patterns row)))
                       :bindings bindings
                       :branch row-branch)
                      specialized-rows))))))
            (when specialized-rows
              (let* ((ordered-rows (nreverse specialized-rows))
                     (new-columns (append payload-columns
                                          new-rest-columns))
                     (body-core
                       (compile-branch-matrix
                        state refined-context new-columns
                        ordered-rows refined-result-type span)))
                (push
                 (make-core-case-alternative
                  :constructor-name
                  (core-constructor-spec-name spec)
                  :constructor-unique-id
                  (core-constructor-spec-unique-id spec)
                  :binders binders
                  :body body-core
                  :span span)
                 alternatives))))))
      (let* ((result-term (readback-value result-type-value depth))
             (motive (make-case-motive
                      subject-core subject-type result-term depth span)))
        (make-core-case
         :scrutinee subject-core
         :scrutinee-type (readback-value choice-type depth)
         :result-type result-term
         :motive motive
         :alternatives (nreverse alternatives)
         :span span)))))

(defun compile-branch-acc-column
    (state context column rest-columns rows result-type-value span)
  (let* ((global-env (elaboration-state-global-env state))
         (acc-type (force-semantic-value (branch-column-type column)))
         (domains (sem-acc-type-types acc-type))
         (relation (sem-acc-type-relation acc-type))
         (indices (sem-acc-type-indices acc-type))
         (subject-core (branch-column-core column))
         (subject-type (branch-column-type column))
         (depth (kernel-context-depth context))
         (target-level
           (when (core-var-p subject-core)
             (- depth 1 (core-var-index subject-core))))
         (below-type-core
           (make-acc-below-type
            state context domains relation indices depth span))
         (below-type
           (kernel-evaluate-type global-env context below-type-core))
         (binder
           (make-core-binder
            :name "$acc-below"
            :type (readback-value below-type depth)
            :multiplicity :default
            :visibility :explicit
            :span span))
         (below-value (make-sem-neutral-var depth))
         (extended-context
           (kernel-context-extend
            context (core-binder-name binder) below-type
            :multiplicity :default
            :visibility :explicit
            :span span))
         (constructor-value
           (make-sem-acc-intro
            :types domains
            :relation relation
            :indices indices
            :below below-value
            :term nil
            :span span))
         (refinements
           (when (and (integerp target-level) (>= target-level 0))
             (list (cons target-level constructor-value))))
         (refined-context
           (if refinements
               (kernel-refine-context
                extended-context target-level constructor-value)
               extended-context))
         (payload-column
           (make-branch-column
            :core (make-core-var :index 0 :span span)
            :type (apply-match-refinements below-type refinements)
            :value below-value))
         (refined-rest-columns
           (mapcar (lambda (rest-column)
                     (shift-refine-column
                      rest-column 1 refinements))
                   rest-columns))
         (refined-result-type
           (apply-match-refinements result-type-value refinements))
         (specialized-rows nil))
    (dolist (row rows)
      (let* ((pattern (first (branch-row-patterns row)))
             (info (branch-pattern-decompose
                    pattern subject-core subject-type
                    (branch-column-multiplicity column)))
             (kind (branch-pattern-info-kind info))
             (shifted-info-bindings
               (mapcar (lambda (binding)
                         (refine-pattern-binding-for-branch
                          binding 1 refinements))
                       (branch-pattern-info-bindings info)))
             (shifted-row-bindings
               (mapcar (lambda (binding)
                         (refine-pattern-binding-for-branch
                          binding 1 refinements))
                       (branch-row-bindings row)))
             (row-branch (branch-row-branch row)))
        (cond
          ((eq kind :constructor)
           (let* ((constructor-pattern
                    (branch-pattern-info-pattern info))
                  (name (surface-constructor-pattern-name
                         constructor-pattern))
                  (arguments
                    (surface-constructor-pattern-arguments
                     constructor-pattern)))
             (unless (string= name *acc-intro-constructor-name*)
               (elaborate-fail
                :unknown-constructor
                (format nil "Acc type has no constructor ~S" name)
                constructor-pattern))
             (unless (= 1 (length arguments))
               (elaborate-fail
                :constructor-arity
                "AccIntro pattern expects one below argument"
                constructor-pattern))
             (record-semantic-occurrence
              state :name name
              :span (pattern-constructor-name-span constructor-pattern)
              :target-kind :constructor
              :target-id *acc-intro-constructor-unique-id*
              :context context)
             (push
              (make-branch-row
               :patterns (append arguments
                                 (rest (branch-row-patterns row)))
               :bindings (merge-row-bindings
                          shifted-row-bindings
                          shifted-info-bindings pattern)
               :branch row-branch)
              specialized-rows)))
          ((eq kind :irrefutable)
           (push
            (make-branch-row
             :patterns
             (cons (make-surface-wildcard-pattern :span span)
                   (rest (branch-row-patterns row)))
             :bindings (merge-row-bindings
                        shifted-row-bindings
                        shifted-info-bindings pattern)
             :branch row-branch)
            specialized-rows)))))
    (let* ((result-term (readback-value result-type-value depth))
           (motive (make-case-motive
                    subject-core subject-type result-term depth span))
           (ordered-rows (nreverse specialized-rows))
           (alternatives
             (if (null ordered-rows)
                 nil
                 (list
                  (make-core-case-alternative
                   :constructor-name *acc-intro-constructor-name*
                   :constructor-unique-id
                   *acc-intro-constructor-unique-id*
                   :binders (list binder)
                   :body (compile-branch-matrix
                          state refined-context
                          (cons payload-column refined-rest-columns)
                          ordered-rows refined-result-type span)
                   :span span)))))
      (make-core-case
       :scrutinee subject-core
       :scrutinee-type (readback-value acc-type depth)
       :result-type result-term
       :motive motive
       :alternatives alternatives
       :span span))))

(defun compile-branch-record-column
    (state context column rest-columns rows result-type-value span)
  (let* ((forced-type (unwrap-semantic-newtype
                       (force-semantic-value (branch-column-type column))))
         (fields (core-record-type-fields
                  (sem-record-type-term forced-type)))
         (subject-core (branch-column-core column))
         (subject-value (branch-column-value column))
         (prior-values
           (record-field-projection-values
            subject-value fields (length fields)))
         (field-columns
           (loop for field in fields
                 for index from 0
                 collect (let* ((projection-values
                                  (subseq prior-values 0 index))
                                (field-type
                                  (instantiate-record-field-type
                                   forced-type index projection-values))
                                (field-value
                                  (project-record-field-value
                                   subject-value field)))
                           (make-branch-column
                            :core (make-core-projection
                                   :object subject-core
                                   :key (core-field-name field)
                                   :span (or (core-field-span field) span))
                            :type field-type
                            :value field-value
                            :multiplicity
                            (core-field-multiplicity field)))))
         (specialized-rows nil))
    (dolist (row rows)
      (let* ((pattern (first (branch-row-patterns row)))
             (info (branch-pattern-decompose
                    pattern subject-core
                    (branch-column-type column)
                    (branch-column-multiplicity column)))
             (kind (branch-pattern-info-kind info))
             (info-bindings (branch-pattern-info-bindings info))
             (row-branch (branch-row-branch row)))
        (cond
          ((eq kind :record)
           (let* ((record-pattern (branch-pattern-info-pattern info))
                  (entry-patterns
                    (mapcar
                     (lambda (field)
                       (let* ((key (core-field-name field))
                              (entry
                                (find key
                                      (surface-record-pattern-entries
                                       record-pattern)
                                      :key #'surface-record-pattern-entry-key
                                      :test #'equal)))
                         (if entry
                             (surface-record-pattern-entry-pattern entry)
                             (make-surface-wildcard-pattern :span span))))
                     fields)))
             (push
              (make-branch-row
               :patterns (append entry-patterns
                                 (rest (branch-row-patterns row)))
               :bindings (merge-row-bindings
                          (branch-row-bindings row)
                          info-bindings pattern)
               :branch row-branch)
              specialized-rows)))
          ((eq kind :irrefutable)
           (push
            (make-branch-row
             :patterns (append
                        (make-list (length fields)
                                   :initial-element
                                   (make-surface-wildcard-pattern :span span))
                        (rest (branch-row-patterns row)))
             :bindings (merge-row-bindings
                        (branch-row-bindings row)
                        info-bindings pattern)
             :branch row-branch)
            specialized-rows))
          ((eq kind :open)
           (let* ((bindings
                    (merge-row-bindings
                     (branch-row-bindings row)
                     info-bindings pattern)))
             (dolist (field fields)
               (let* ((key (core-field-name field))
                      (index (position field fields)))
                 (setf bindings
                       (merge-row-bindings
                        bindings
                        (list (make-pattern-binding
                               :name key
                               :type (instantiate-record-field-type
                                      forced-type index
                                      (subseq prior-values 0 index))
                               :core (make-core-projection
                                      :object subject-core
                                      :key key
                                      :span (or (core-field-span field)
                                                span))
                               :multiplicity
                               (core-field-multiplicity field)
                               :span (or (core-field-span field)
                                         span)))
                        pattern))))
             (push
              (make-branch-row
               :patterns (rest (branch-row-patterns row))
               :bindings bindings
               :branch row-branch)
              specialized-rows)))
          (t
           (elaborate-fail
            :not-a-choice
            "constructor pattern requires a choice type"
            pattern
            :span (or (surface-span pattern) span)
            :actual (branch-column-type column))))))
    (compile-branch-matrix
     state context
     (append field-columns rest-columns)
     (nreverse specialized-rows)
     result-type-value span)))

(defun compile-branch-family-column
    (state context info column rest-columns rows result-type-value span)
  (let* ((candidates (family-case-all-candidates info))
         (spine-args (core-family-info-spine-args info))
         (depth (kernel-context-depth context))
         (subject-core (branch-column-core column))
         (subject-type (branch-column-type column))
         (alternatives nil))
    (dolist (candidate candidates)
      (let* ((spec (cdr candidate))
             (name (core-constructor-spec-name spec))
             (uid (core-constructor-spec-unique-id spec))
             (plan (family-case-branch-plan info name uid depth)))
        (multiple-value-bind (status context-substitutions all-substs index-values)
            (family-case-unify-branch plan spine-args depth)
          (declare (ignore index-values))
          (unless (eq status :impossible)
            (let* ((bc (length (core-family-branch-plan-index-binder-types plan)))
                   (payload-types
                     (family-case-plan-payload-types plan all-substs))
                   (refined-outer
                     (family-case-context-refine context context-substitutions))
                   (plan-index-types
                     (family-case-plan-index-binder-types plan all-substs))
                   (index-binders nil)
                   (idx-context refined-outer))
              (loop for ty in plan-index-types
                    for j from 0
                    do (let ((b (make-core-binder
                                 :name (format nil "$index-binder~D" j)
                                 :type (readback-value ty (+ depth j))
                                 :multiplicity :erased
                                 :visibility :explicit
                                 :span span)))
                         (setf index-binders (append index-binders (list b)))
                         (setf idx-context
                               (kernel-context-extend
                                idx-context (core-binder-name b) ty
                                :multiplicity :erased :visibility :explicit
                                :span span))))
              (let* ((binders nil)
                     (branch-context idx-context)
                     (runtime-count (length payload-types))
                     (proof-binders (core-constructor-spec-proof-binders spec))
                     (all-payload-types payload-types))
                (loop for payload-type in payload-types
                      for index from 0
                      do (let* ((payload-mult
                                  (effective-constructor-payload-multiplicity
                                   payload-type
                                   (core-constructor-payload-multiplicity
                                    spec index)))
                                (b (make-core-binder
                                    :name (format nil "$branch-payload~D" index)
                                    :type (readback-value payload-type (+ depth bc index))
                                    :multiplicity (if (mc-erased-type-p payload-type)
                                                      :erased
                                                      payload-mult)
                                    :visibility :explicit
                                    :span span)))
                           (setf binders (append binders (list b)))
                           (setf branch-context
                                 (kernel-context-extend
                                  branch-context (core-binder-name b) payload-type
                                  :multiplicity (core-binder-multiplicity b)
                                  :visibility (core-binder-visibility b)
                                  :span span))))
                (when proof-binders
                  (let* ((branch-choice
                           (family-apply-substs
                            (core-family-branch-plan-choice-type plan)
                            all-substs))
                         (runtime-neutrals
                           (loop for i from 0 below runtime-count
                                 collect (make-sem-neutral-var (+ depth bc i))))
                         (choice-global-env (sem-choice-type-global-env branch-choice))
                         (proof-env (semantic-env-extend
                                     (sem-choice-type-env branch-choice)
                                     runtime-neutrals))
                         (proof-types nil))
                    (loop for pb in proof-binders
                          for j from 0
                          do (let* ((pty (force-semantic-value
                                          (eval-core (core-binder-type pb)
                                                     proof-env choice-global-env)))
                                    (b (make-core-binder
                                        :name (format nil "$branch-proof~D" j)
                                        :type (readback-value
                                               pty (+ depth bc runtime-count j))
                                        :multiplicity :erased
                                        :visibility :explicit
                                        :span span)))
                               (push pty proof-types)
                               (setf binders (append binders (list b)))
                               (setf branch-context
                                     (kernel-context-extend
                                      branch-context (core-binder-name b) pty
                                      :multiplicity :erased
                                      :visibility :explicit
                                      :span span))
                               (setf proof-env
                                     (semantic-env-extend
                                      proof-env
                                      (list (make-sem-neutral-var
                                             (+ depth bc runtime-count j)))))))
                    (setf all-payload-types
                          (append payload-types (nreverse proof-types)))))
                (let* ((total-count (length all-payload-types))
                       (payload-columns
                         (loop for index from 0 below total-count
                               for payload-type in all-payload-types
                               for b in binders
                               collect (make-branch-column
                                        :core (make-core-var
                                               :index (- total-count 1 index)
                                               :span span)
                                        :type payload-type
                                        :value (make-sem-neutral-var (+ depth bc index))
                                        :multiplicity
                                        (if (>= index runtime-count)
                                            :erased
                                            (core-binder-multiplicity b)))))
                       (new-rest-columns
                         (mapcar
                          (lambda (rest-column)
                            (make-branch-column
                             :core (core-shift (branch-column-core rest-column)
                                               (+ total-count bc) 0)
                             :type (apply-match-refinements
                                    (branch-column-type rest-column)
                                    context-substitutions)
                             :value (apply-match-refinements
                                     (branch-column-value rest-column)
                                     context-substitutions)
                             :multiplicity (branch-column-multiplicity rest-column)))
                          rest-columns))
                       (refined-result-type
                         (apply-match-refinements result-type-value context-substitutions))
                       (specialized-rows nil))
                  (dolist (row rows)
                    (let* ((pattern (first (branch-row-patterns row)))
                           (pinfo (branch-pattern-decompose
                                   pattern subject-core subject-type
                                   (branch-column-multiplicity column)))
                           (kind (branch-pattern-info-kind pinfo))
                           (shifted-info-bindings
                             (mapcar (lambda (binding)
                                       (refine-pattern-binding-for-branch
                                        binding (+ total-count bc)
                                        context-substitutions))
                                     (branch-pattern-info-bindings pinfo)))
                           (shifted-row-bindings
                             (mapcar (lambda (binding)
                                       (refine-pattern-binding-for-branch
                                        binding (+ total-count bc)
                                        context-substitutions))
                                     (branch-row-bindings row)))
                           (row-branch (branch-row-branch row)))
                      (cond
                        ((and (eq kind :constructor)
                              (branch-constructor-pattern-matches-p
                               (branch-pattern-info-pattern pinfo) spec))
                         (let* ((constructor-pattern
                                  (branch-pattern-info-pattern pinfo))
                                (arguments
                                  (pattern-constructor-all-arguments
                                   constructor-pattern spec span)))
                           (record-semantic-occurrence
                            state :name name
                            :span (pattern-constructor-name-span
                                   constructor-pattern)
                            :target-kind :constructor
                            :target-id (core-constructor-spec-unique-id spec)
                            :type (constructor-callable-type
                                   state refined-outer
                                   (core-family-branch-plan-choice-type plan)
                                   spec payload-types)
                            :context refined-outer)
                           (push (make-branch-row
                                  :patterns (append arguments
                                                    (rest (branch-row-patterns row)))
                                  :bindings (merge-row-bindings
                                             shifted-row-bindings
                                             shifted-info-bindings pattern)
                                  :branch row-branch)
                                 specialized-rows)))
                        ((eq kind :irrefutable)
                         (push (make-branch-row
                                :patterns
                                (append (make-list total-count
                                                   :initial-element
                                                   (make-surface-wildcard-pattern
                                                    :span span))
                                        (rest (branch-row-patterns row)))
                                :bindings (merge-row-bindings
                                           shifted-row-bindings
                                           shifted-info-bindings pattern)
                                :branch row-branch)
                               specialized-rows)))))
                  (when specialized-rows
                    (push
                     (make-core-case-alternative
                      :constructor-name name
                      :constructor-unique-id uid
                      :binders binders
                      :index-binders index-binders
                      :body (compile-branch-matrix
                             state branch-context
                             (append payload-columns new-rest-columns)
                             (nreverse specialized-rows)
                             refined-result-type span)
                      :span span)
                     alternatives)))))))))
    (let* ((result-term (readback-value result-type-value depth))
           (motive (make-case-motive subject-core subject-type result-term depth span)))
      (make-core-case
       :scrutinee subject-core
       :scrutinee-type (readback-value subject-type depth)
       :result-type result-term
       :motive motive
       :alternatives (nreverse alternatives)
       :span span))))

(defun compile-branch-literal-column
    (state context column rest-columns rows infos result-type-value span)
  (let* ((subject-core (branch-column-core column))
         (subject-type (branch-column-type column))
         (info (scalar-pattern-type-info subject-type))
         (depth (kernel-context-depth context))
         (test-info (find-if (lambda (bi)
                               (member (branch-pattern-info-kind bi)
                                       '(:literal :range)))
                             infos))
         (test-pat (branch-pattern-info-pattern test-info)))
    ;; Validate every literal/range pattern in this column upfront
    (dolist (bi infos)
      (when (member (branch-pattern-info-kind bi) '(:literal :range))
        (validate-literal-or-range-pattern
         (branch-pattern-info-pattern bi) info subject-type)))
    (let ((matched-rows nil)
          (fallback-rows nil))
      (loop for row in rows
            for bi in infos
            for kind = (branch-pattern-info-kind bi)
            for pat = (branch-pattern-info-pattern bi)
            do (cond
                 ((eq kind :irrefutable)
                  (let ((stripped
                          (make-branch-row
                           :patterns (rest (branch-row-patterns row))
                           :bindings (merge-row-bindings
                                      (branch-row-bindings row)
                                      (branch-pattern-info-bindings bi)
                                      (first (branch-row-patterns row)))
                           :branch (branch-row-branch row))))
                    (push stripped matched-rows)
                    (push row fallback-rows)))
                 ((and (member kind '(:literal :range))
                       (scalar-pattern-equal-p pat test-pat))
                  (push (make-branch-row
                         :patterns (rest (branch-row-patterns row))
                         :bindings (merge-row-bindings
                                    (branch-row-bindings row)
                                    (branch-pattern-info-bindings bi)
                                    (first (branch-row-patterns row)))
                         :branch (branch-row-branch row))
                        matched-rows))
                 (t
                  (push row fallback-rows))))
      (let* ((matched-rows (nreverse matched-rows))
             (fallback-rows (nreverse fallback-rows))
             (then-core
               (compile-branch-matrix
                state context rest-columns matched-rows
                result-type-value span)))
        (if (null fallback-rows)
            then-core
            (let ((else-core
                    (compile-branch-matrix
                     state context (cons column rest-columns) fallback-rows
                     result-type-value span)))
              (build-literal-pattern-case
               state depth subject-core test-pat info
               then-core else-core result-type-value span)))))))

(defun compile-branch-matrix
    (state context columns rows result-type-value span)
  (cond
    ((null rows)
     (let ((empty-col
             (find-if (lambda (col)
                        (let ((ft (unwrap-semantic-newtype
                                   (force-semantic-value (branch-column-type col)))))
                          (and (sem-choice-type-p ft)
                               (null (sem-choice-constructor-specs ft)))))
                      columns)))
       (if empty-col
           (let* ((depth (kernel-context-depth context))
                  (subject-core (branch-column-core empty-col))
                  (subject-type (branch-column-type empty-col))
                  (result-term (readback-value result-type-value depth))
                  (motive (make-case-motive
                           subject-core subject-type result-term depth span)))
             (make-core-case
              :scrutinee subject-core
              :scrutinee-type (readback-value subject-type depth)
              :result-type result-term
              :motive motive
              :alternatives nil
              :span span))
           (elaborate-fail
            :non-exhaustive-pattern
            "no branch matches the scrutinee"
            nil
            :span span))))
    ((null columns)
     (branch-compile-leaft-row
      state context (first rows) result-type-value))
    (t
     (let* ((column (first columns))
            (subject-core (branch-column-core column))
            (subject-type (branch-column-type column))
            (infos (mapcar
                    (lambda (row)
                      (branch-pattern-decompose
                       (first (branch-row-patterns row))
                       subject-core subject-type
                       (branch-column-multiplicity column)))
                    rows)))
       (if (every (lambda (info)
                    (eq (branch-pattern-info-kind info) :irrefutable))
                  infos)
           (let ((new-rows
                   (loop for row in rows
                         for info in infos
                         collect
                         (make-branch-row
                          :patterns (rest (branch-row-patterns row))
                          :bindings
                          (merge-row-bindings
                           (branch-row-bindings row)
                           (branch-pattern-info-bindings info)
                           (first (branch-row-patterns row)))
                          :branch (branch-row-branch row)))))
             (compile-branch-matrix
              state context (rest columns) new-rows
              result-type-value span))
           (let* ((forced-type
                    (unwrap-semantic-newtype
                     (force-semantic-value subject-type))))
             (cond
               ((sem-equal-type-p forced-type)
                (compile-branch-equal-column
                 state context column (rest columns) rows
                 result-type-value span))
               ((sem-acc-type-p forced-type)
                (compile-branch-acc-column
                 state context column (rest columns) rows
                 result-type-value span))
               ((sem-choice-type-p forced-type)
                (compile-branch-choice-column
                 state context column (rest columns) rows infos
                 result-type-value span))
               ((sem-record-type-p forced-type)
                (compile-branch-record-column
                 state context column (rest columns) rows
                 result-type-value span))
               ((some (lambda (bi)
                        (member (branch-pattern-info-kind bi)
                                '(:literal :range)))
                      infos)
                (compile-branch-literal-column
                 state context column (rest columns) rows infos
                 result-type-value span))
               (t
                (let ((info (and (sem-neutral-p forced-type)
                                 (family-case-schemas
                                  (elaboration-state-global-env state)
                                  forced-type))))
                  (if info
                      (compile-branch-family-column
                       state context info column (rest columns) rows
                       result-type-value span)
                      (elaborate-fail :not-a-choice
                                      "constructor pattern requires a choice type"
                                      nil
                                      :span span
                                      :actual subject-type)))))))))))

(defun branch-pattern-matrix-rows (branches param-count)
  (mapcar
   (lambda (branch)
     (mapcar
      (lambda (parameter)
        (surface-pattern-parameter-pattern parameter))
      (normalized-branch-parameters branch param-count)))
   branches))

(defun compile-branch-decision-tree
    (state context param-items result-type-value branches span)
  (let* ((columns
           (mapcar
            (lambda (item)
              (make-branch-column
               :core (second item)
               :type (third item)
               :value (fourth item)
               :multiplicity (or (fifth item) :default)))
            param-items))
         (rows (loop for branch in branches
                     for raw-row in (branch-pattern-matrix-rows
                                     branches (length param-items))
                     nconc (loop for expanded in (expand-pattern-row-or raw-row)
                                 collect (make-branch-row
                                          :patterns expanded
                                          :bindings nil
                                          :branch branch)))))
    (compile-branch-matrix
     state context columns rows result-type-value span)))
