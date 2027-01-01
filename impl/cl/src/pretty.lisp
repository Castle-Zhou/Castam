(in-package #:castam)

(defparameter *format-line-width* 80)

;;;; Doc layout engine

(defstruct fmt-text text)
(defstruct fmt-line)
(defstruct fmt-softline)
(defstruct fmt-hardline)
(defstruct fmt-hug-fence)
(defstruct fmt-concat parts)
(defstruct fmt-nest amount doc)
(defstruct fmt-group doc id)
(defstruct fmt-if-break break-doc flat-doc group-id)

(defun fempty ()
  (make-fmt-concat :parts nil))

(defun ftext (text)
  (if (or (null text) (zerop (length text)))
      (fempty)
      (make-fmt-text :text text)))

(defun fline ()
  (make-fmt-line))

(defun fsoftline ()
  (make-fmt-softline))

(defun fhardline ()
  (make-fmt-hardline))

(defun fhug-fence ()
  (make-fmt-hug-fence))

(defun fconcat (&rest docs)
  (let ((parts nil))
    (labels ((add (doc)
               (cond
                 ((null doc) nil)
                 ((fmt-concat-p doc)
                  (dolist (part (fmt-concat-parts doc))
                    (add part)))
                 ((consp doc)
                  (dolist (part doc) (add part)))
                 ((vectorp doc)
                  (loop for part across doc do (add part)))
                 (t (push doc parts)))))
      (dolist (doc docs) (add doc)))
    (let ((parts (nreverse parts)))
      (cond
        ((null parts) (fempty))
        ((null (rest parts)) (first parts))
        (t (make-fmt-concat :parts parts))))))

(defun fnest (amount doc)
  (if (zerop amount)
      doc
      (make-fmt-nest :amount amount :doc doc)))

(defun fgroup (doc &key id)
  (make-fmt-group :doc doc :id id))

(defun fif-break (break-doc flat-doc &optional group-id)
  (make-fmt-if-break :break-doc break-doc
                     :flat-doc flat-doc
                     :group-id group-id))

(defun fjoin (separator docs)
  (if (null docs)
      (fempty)
      (let ((result (first docs)))
        (dolist (doc (rest docs) result)
          (setf result (fconcat result separator doc))))))

(defun fmt-compute-forced-breaks (doc)
  "Return two hash tables: forced-groups (by fmt-group object) and forced-ids (by group id)."
  (let ((forced-groups (make-hash-table :test #'eq))
        (forced-ids (make-hash-table :test #'eq)))
    (labels ((walk (current)
               (typecase current
                 (fmt-hardline t)
                 (fmt-concat
                  (let ((breaks-p nil))
                    (dolist (part (fmt-concat-parts current) breaks-p)
                      (when (walk part)
                        (setf breaks-p t)))))
                 (fmt-nest
                  (walk (fmt-nest-doc current)))
                 (fmt-group
                  (let ((child-breaks-p (walk (fmt-group-doc current))))
                    (when child-breaks-p
                      (setf (gethash current forced-groups) t)
                      (when (fmt-group-id current)
                        (setf (gethash (fmt-group-id current) forced-ids) t)))
                    child-breaks-p))
                 (fmt-if-break
                  (let ((b (walk (fmt-if-break-break-doc current)))
                        (f (walk (fmt-if-break-flat-doc current))))
                    (or f (and b nil))))
                 (t nil))))
      (walk doc)
      (values forced-groups forced-ids))))

(defun fmt-doc-flat-width (doc limit)
  (let ((remaining limit))
    (labels ((walk (current)
               (typecase current
                 (fmt-text
                  (decf remaining (length (fmt-text-text current))))
                 (fmt-line
                  (decf remaining))
                 (fmt-softline
                  (decf remaining 0))
                 (fmt-hardline
                  (return-from fmt-doc-flat-width nil))
                 (fmt-concat
                  (dolist (part (fmt-concat-parts current))
                    (when (< remaining 0)
                      (return-from fmt-doc-flat-width nil))
                    (walk part)))
                 (fmt-nest
                  (walk (fmt-nest-doc current)))
                 (fmt-group
                  (walk (fmt-group-doc current)))
                 (fmt-if-break
                  (walk (fmt-if-break-flat-doc current)))
                 (t nil))))
      (walk doc)
      (when (>= remaining 0)
        (- limit remaining)))))

(defun fmt-group-broken-p (id current-mode forced-ids broken-ids)
  (if id
      (or (gethash id broken-ids)
          (gethash id forced-ids))
      (eq current-mode :break)))

(defun fmt-fits-p (next rest-cmds rem forced-groups forced-ids broken-ids)
  "Check whether NEXT followed by REST-CMDS fits on the current line within REM columns."
  (let ((remaining rem)
        (work (list (list (first next) (second next) (third next) nil)))
        (rest-tail rest-cmds))
    (loop
      (when (< remaining 0)
        (return nil))
      (let ((cmd (cond
                   (work (pop work))
                   (rest-tail
                    (let ((item (pop rest-tail)))
                      (list (first item) (second item) (third item) t)))
                   (t (return t)))))
        (destructuring-bind (indent mode current rest-p) cmd
          (declare (ignore indent))
          (cond
            ((fmt-text-p current)
             (decf remaining (length (fmt-text-text current))))
            ((fmt-line-p current)
             (if (eq mode :flat)
                 (decf remaining)
                 (return t)))
            ((fmt-softline-p current)
             (unless (eq mode :flat)
               (return t)))
            ((fmt-hardline-p current)
             (return t))
            ((fmt-hug-fence-p current)
             (when rest-p
               (return t)))
            ((fmt-concat-p current)
             (dolist (part (reverse (fmt-concat-parts current)))
               (push (list 0 mode part rest-p) work)))
            ((fmt-nest-p current)
             (push (list 0 mode (fmt-nest-doc current) rest-p) work))
            ((fmt-group-p current)
             (let ((child-mode (if (gethash current forced-groups)
                                   :break
                                   :flat)))
               (push (list 0 child-mode (fmt-group-doc current) rest-p) work)))
            ((fmt-if-break-p current)
             (let ((chosen (if (fmt-group-broken-p
                                (fmt-if-break-group-id current)
                                mode forced-ids broken-ids)
                               (fmt-if-break-break-doc current)
                               (fmt-if-break-flat-doc current))))
               (push (list 0 mode chosen rest-p) work)))))))))

(defun render-fmt-doc (doc width)
  (multiple-value-bind (forced-groups forced-ids)
      (fmt-compute-forced-breaks doc)
    (let ((output (make-string-output-stream))
          (col 0)
          (pending-indent nil)
          (broken-ids (make-hash-table :test #'eq)))
      (labels ((write-indent ()
                 (when pending-indent
                   (loop repeat pending-indent
                         do (write-char #\Space output))
                   (setf col pending-indent
                         pending-indent nil)))
               (write-text (text)
                 (when (plusp (length text))
                   (write-indent)
                   (write-string text output)
                   (incf col (length text))))
               (newline (indent)
                 (write-char #\Newline output)
                 (setf col indent
                       pending-indent indent)))
        (let ((stack (list (list 0 :break doc))))
          (loop while stack
                do (destructuring-bind (indent mode current) (pop stack)
                     (cond
                       ((fmt-text-p current)
                        (write-text (fmt-text-text current)))
                       ((fmt-line-p current)
                        (if (eq mode :flat)
                            (progn
                              (write-indent)
                              (write-char #\Space output)
                              (incf col))
                            (newline indent)))
                       ((fmt-softline-p current)
                        (unless (eq mode :flat)
                          (newline indent)))
                       ((fmt-hardline-p current)
                        (newline indent))
                       ((fmt-hug-fence-p current)
                        nil)
                       ((fmt-concat-p current)
                        (dolist (part (reverse (fmt-concat-parts current)))
                          (push (list indent mode part) stack)))
                       ((fmt-nest-p current)
                        (push (list (+ indent (fmt-nest-amount current))
                                    mode
                                    (fmt-nest-doc current))
                              stack))
                       ((fmt-group-p current)
                        (let* ((child (fmt-group-doc current))
                               (id (fmt-group-id current))
                               (forced-p (gethash current forced-groups))
                               (child-mode
                                 (cond
                                   (forced-p :break)
                                   ((eq mode :flat) :flat)
                                   ((fmt-fits-p
                                     (list indent :flat child)
                                     stack
                                     (- width col)
                                     forced-groups
                                     forced-ids
                                     broken-ids)
                                    :flat)
                                   (t :break))))
                          (when (and id (eq child-mode :break))
                            (setf (gethash id broken-ids) t))
                          (push (list indent child-mode child) stack)))
                       ((fmt-if-break-p current)
                        (let ((chosen (if (fmt-group-broken-p
                                           (fmt-if-break-group-id current)
                                           mode forced-ids broken-ids)
                                          (fmt-if-break-break-doc current)
                                          (fmt-if-break-flat-doc current))))
                          (push (list indent mode chosen) stack)))))))
        (get-output-stream-string output)))))


;;;; Core term pretty-printer

(defvar *repl-binder-scope* nil)
(defvar *meta-display-table* nil)
(defvar *meta-display-counter* 0)

(defun repl-meta-display-label (cell)
  (if *meta-display-table*
      (or (gethash cell *meta-display-table*)
          (setf (gethash cell *meta-display-table*)
                (incf *meta-display-counter*)))
      (meta-cell-id cell)))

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
  (let ((inner-mult
          (cond
            ((core-multiplicity-p term) (core-multiplicity-kind term))
            ((core-pi-group-p term) (core-pi-group-multiplicity term))
            (t :default))))
    (if (and (not (eq multiplicity :default))
             (eq multiplicity inner-mult))
        (repl-core-term-doc term)
        (fconcat (ftext (repl-multiplicity-prefix multiplicity))
                 (repl-core-term-doc term)))))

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

(defun pretty-type-level-term-p (term)
  (cond
    ((core-universe-p term) t)
    ((core-pi-group-p term)
     (pretty-type-level-term-p (core-pi-group-result term)))
    ((core-lam-group-p term)
     (pretty-type-level-term-p (core-lam-group-body term)))
    ((core-multiplicity-p term)
     (pretty-type-level-term-p (core-multiplicity-type term)))
    (t nil)))

(defun repl-binder-doc (binder &optional display-name)
  (let* ((name (or display-name (core-binder-name binder)))
         (type (core-binder-type binder))
         (raw-mult (core-binder-multiplicity binder))
         (multiplicity
           (if (and (eq (core-binder-visibility binder) :implicit)
                    (eq raw-mult :erased)
                    (pretty-type-level-term-p type))
               :default
               raw-mult)))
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
                    (core-pi-group-result-multiplicity term)))))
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
                      (core-field-multiplicity field)))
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
        (:character (format-character-literal (core-literal-value term)))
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

