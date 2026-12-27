(in-package #:castam)

(defparameter *format-line-width* 80)

;;;; Doc layout engine

(defstruct fmt-text text)
(defstruct fmt-line)
(defstruct fmt-softline)
(defstruct fmt-hardline)
(defstruct fmt-break-parent)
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

(defun fbreak-parent ()
  (make-fmt-break-parent))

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
                 (fmt-break-parent t)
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
                 (fmt-break-parent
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
            ((fmt-break-parent-p current)
             nil)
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
                       ((fmt-break-parent-p current)
                        nil)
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

;;;; Comment attachment

(defstruct fmt-state
  (leading (make-hash-table :test #'eq))
  (trailing (make-hash-table :test #'eq))
  (tail nil)
  (comment-cache (make-hash-table :test #'eq)))

(defvar *fmt-state* (make-fmt-state))

(defun fmt-pos<= (line1 column1 line2 column2)
  (or (< line1 line2)
      (and (= line1 line2) (<= column1 column2))))

(defun fmt-pos< (line1 column1 line2 column2)
  (or (< line1 line2)
      (and (= line1 line2) (< column1 column2))))

(defun fmt-node-start-pos (node)
  (let ((span (surface-node-span node)))
    (when span
      (list (span-start-line span) (span-start-column span)))))

(defun fmt-node-end-pos (node)
  (let ((span (surface-node-span node)))
    (when span
      (list (span-end-line span) (span-end-column span)))))

(defun fmt-collect-nodes (program)
  (let ((nodes nil)
        (seen (make-hash-table :test #'eq)))
    (labels ((walk (value)
               (cond
                 ((null value) nil)
                 ((typep value 'span) nil)
                 ((typep value 'structure-object)
                  (unless (gethash value seen)
                    (setf (gethash value seen) t)
                    (unless (typep value 'surface-program)
                      (push value nodes))
                    (dolist (slot (sb-mop:class-slots (class-of value)))
                      (let* ((name (sb-mop:slot-definition-name slot)))
                        (when (slot-boundp value name)
                          (walk (slot-value value name)))))))
                 ((consp value)
                  (dolist (item value) (walk item)))
                 ((vectorp value)
                  (loop for item across value do (walk item)))
                 (t nil))))
      (walk program)
      (nreverse nodes))))

(defun fmt-attach-comments (program comments &optional (state *fmt-state*))
  (let ((nodes (fmt-collect-nodes program))
        (leading (make-hash-table :test #'eq))
        (trailing (make-hash-table :test #'eq))
        (tail nil))
    (dolist (comment comments)
      (let* ((start-line (getf comment :start-line))
             (start-column (getf comment :start-column))
             (end-line (getf comment :end-line))
             (end-column (getf comment :end-column))
             (preceding nil)
             (preceding-end nil)
             (following nil)
             (following-start nil))
        (dolist (node nodes)
          (let ((node-start (fmt-node-start-pos node))
                (node-end (fmt-node-end-pos node)))
            (when (and node-end
                       (fmt-pos<= (first node-end) (second node-end)
                                  start-line start-column))
              (when (or (null preceding-end)
                        (fmt-pos<
                         (first preceding-end) (second preceding-end)
                         (first node-end) (second node-end)))
                (setf preceding node
                      preceding-end node-end)))
            (when (and node-start
                       (fmt-pos<= end-line end-column
                                  (first node-start) (second node-start)))
              (let ((node-end-pos (or (fmt-node-end-pos node)
                                      node-start)))
                (when (or (null following-start)
                          (fmt-pos<
                           (first node-start) (second node-start)
                           (first following-start) (second following-start))
                          (and (equal node-start following-start)
                               (fmt-pos<
                                (first (fmt-node-end-pos following))
                                (second (fmt-node-end-pos following))
                                (first node-end-pos)
                                (second node-end-pos))))
                  (setf following node
                        following-start node-start))))))
        (cond
          ((and preceding
                (= (first preceding-end) start-line))
           (setf (gethash preceding trailing)
                 (append (gethash preceding trailing)
                         (list (list comment t)))))
          (following
           (setf (gethash following leading)
                 (append (gethash following leading)
                         (list comment))))
          (preceding
           (setf (gethash preceding trailing)
                 (append (gethash preceding trailing)
                         (list (list comment nil)))))
          (t
           (push comment tail)))))
    (setf (fmt-state-leading state) leading
          (fmt-state-trailing state) trailing
          (fmt-state-tail state) (nreverse tail)
          (fmt-state-comment-cache state) (make-hash-table :test #'eq))))

(defun fmt-split-string-lines (string)
  (let ((lines nil)
        (start 0)
        (index 0)
        (length (length string)))
    (loop while (< index length)
          do (let ((character (char string index)))
               (cond
                 ((char= character #\NewLine)
                  (push (subseq string start index) lines)
                  (incf index)
                  (setf start index))
                 ((char= character #\Return)
                  (push (subseq string start index) lines)
                  (incf index)
                  (when (and (< index length)
                             (char= (char string index) #\NewLine))
                    (incf index))
                  (setf start index))
                 (t (incf index)))))
    (push (subseq string start length) lines)
    (nreverse lines)))

(defun fmt-strip-comment-indent (line count)
  (let ((index 0)
        (length (length line)))
    (loop while (and (< index length)
                     (< index count)
                     (member (char line index) '(#\Space #\Tab)))
          do (incf index))
    (subseq line index)))

(defun fmt-comment-doc (comment)
  (let* ((lines (fmt-split-string-lines (getf comment :lexeme)))
         (kind (getf comment :kind))
         (doc-p (member kind '(:doc-comment :module-doc-comment)))
         (indent-count (max 0 (1- (or (getf comment :start-column) 1)))))
    (if (null (rest lines))
        (ftext (first lines))
        (fconcat
         (ftext (if doc-p
                    (string-right-trim '(#\Space #\Tab) (first lines))
                    (first lines)))
         (loop for line in (rest lines)
               for stripped = (fmt-strip-comment-indent line indent-count)
               for normalized =
                 (if doc-p
                     (let ((trimmed (string-left-trim '(#\Space #\Tab) stripped)))
                       (if (and (plusp (length trimmed))
                                (char= (char trimmed 0) #\*))
                           (concatenate
                            'string
                            " "
                            (string-right-trim '(#\Space #\Tab) trimmed))
                           (string-right-trim '(#\Space #\Tab) stripped)))
                     stripped)
               collect (fhardline)
               collect (ftext normalized))))))

(defun fmt-leading-doc (node)
  (let ((comments (gethash node (fmt-state-leading *fmt-state*))))
    (if (null comments)
        (fempty)
        (let* ((last-comment (car (last comments)))
               (end-line (getf last-comment :end-line))
               (node-start (fmt-node-start-pos node)))
          (fconcat
           (let ((prev nil))
             (loop for comment in comments
                   collect
                   (prog1
                       (fconcat
                        (when (and prev
                                   (getf prev :end-line)
                                   (getf comment :start-line)
                                   (> (getf comment :start-line)
                                      (1+ (getf prev :end-line))))
                          (fhardline))
                        (fmt-comment-doc comment)
                        (fhardline))
                     (setf prev comment))))
           (when (and end-line node-start
                      (> (first node-start) (1+ end-line)))
             (fhardline)))))))

(defun fmt-trailing-doc (node)
  (let ((entries (gethash node (fmt-state-trailing *fmt-state*))))
    (if (null entries)
        (fempty)
        (fconcat
         (loop for entry in entries
               for comment = (first entry)
               for same-line-p = (second entry)
               collect (if same-line-p
                           (fconcat (ftext " ") (fmt-comment-doc comment))
                           (fconcat (fhardline) (fmt-comment-doc comment))))))))

(defun fmt-subtree-has-comment-p (node)
  (let ((cache (fmt-state-comment-cache *fmt-state*)))
    (multiple-value-bind (cached found-p)
        (gethash node cache)
      (if found-p
          cached
          (labels ((value-has-comment-p (value)
                     (cond
                       ((null value) nil)
                       ((typep value 'span) nil)
                       ((typep value 'structure-object)
                        (or (not (null
                                  (gethash value
                                           (fmt-state-leading *fmt-state*))))
                            (not (null
                                  (gethash value
                                           (fmt-state-trailing *fmt-state*))))
                            (when (not (typep value 'surface-program))
                              (loop for slot in
                                    (sb-mop:class-slots (class-of value))
                                    for name =
                                      (sb-mop:slot-definition-name slot)
                                    when (and (slot-boundp value name)
                                              (value-has-comment-p
                                               (slot-value value name)))
                                      return t))))
                       ((consp value)
                        (some #'value-has-comment-p value))
                       ((vectorp value)
                        (loop for item across value
                              thereis (value-has-comment-p item)))
                       (t nil))))
            (let ((result (value-has-comment-p node)))
              (setf (gethash node cache) result)
              result))))))

(defun fmt-comment-wrap (node doc)
  (fconcat (fmt-leading-doc node)
           doc
           (fmt-trailing-doc node)))

;;;; Precedence and generic rendering

(defun fmt-infix-precedence (operator)
  (cond
    ((string= operator "|>") 15)
    ((string= operator "||") 25)
    ((string= operator "&&") 30)
    ((member operator '("==" "!=" "<" ">" "<=" ">=") :test #'string=) 40)
    ((member operator '("+" "-") :test #'string=) 50)
    ((member operator '("*" "/" "%") :test #'string=) 60)
    (t 50)))

(defparameter *fmt-node-precedence-table*
  '((surface-branches . 5)
    (surface-where . 8)
    (surface-lambda . 10)
    (surface-function-type . 20)
    (surface-if . 10)
    (surface-let . 10)
    (surface-do . 80)
    (surface-match . 80)
    (surface-infix . nil)
    (surface-prefix . 70)
    (surface-as . 70)
    (surface-multiplicity . 70)
    (surface-total . 70)
    (surface-projection . 80)
    (surface-application . 80)
    (surface-rewrite-block . 80)
    (surface-implicit-application . 80)
    (t . 100)))

(defun fmt-special-pipe-p (node)
  (and (surface-infix-p node)
       (string= (surface-infix-operator node) "|>")
       (or (surface-branches-p (surface-infix-right node))
           (surface-lambda-p (surface-infix-right node)))))

(defun fmt-infix-chain-doc (node precedence)
  (let* ((left (surface-infix-left node))
         (operator (surface-infix-operator node))
         (right (surface-infix-right node)))
    (fconcat
     (if (and (surface-infix-p left)
              (= (fmt-infix-precedence (surface-infix-operator left)) precedence)
              (not (fmt-special-pipe-p left)))
         (fmt-infix-chain-doc left precedence)
         (fmt-node left precedence))
     (fnest 2
            (fconcat
             (fline)
             (ftext (format nil "~A " operator))
             (fmt-node right (1+ precedence)))))))

(defstruct fmt-render-context
  (non-last-p nil))

(defun fmt-node-precedence (node)
  (loop for (type . precedence) in *fmt-node-precedence-table*
        when (typep node type)
          return (if precedence
                     precedence
                     (fmt-infix-precedence
                      (surface-infix-operator node)))))

(defun fmt-node-core (node min-precedence context)
  (let ((doc (fmt-render node (or context (make-fmt-render-context)))))
    (if (< (fmt-node-precedence node) min-precedence)
        (fconcat (ftext "(") doc (ftext ")"))
        doc)))

(defun fmt-item-doc (node core &key prefix suffix)
  (fconcat (fmt-leading-doc node)
           (or prefix (fempty))
           core
           (or suffix (fempty))
           (fmt-trailing-doc node)))

(defun fmt-node (node &optional (min-precedence 0))
  (fmt-item-doc
   node
   (fmt-node-core node min-precedence nil)))

(defun fmt-string-literal (string)
  (with-output-to-string (stream)
    (write-char #\" stream)
    (loop for character across string
          do (case character
               (#\" (write-string "\\\"" stream))
               (#\\ (write-string "\\\\" stream))
               (#\NewLine (write-string "\\n" stream))
               (#\Tab (write-string "\\t" stream))
               (otherwise (write-char character stream))))
    (write-char #\" stream)))

(defun fmt-constrained-header-doc (open close parameters constraints &key group-id)
  (let* ((param-docs (mapcar (lambda (parameter)
                               (fmt-node parameter 0))
                             parameters))
         (constraint-docs (mapcar (lambda (constraint)
                                    (fmt-node constraint 0))
                                  constraints))
         (params-part
           (when param-docs
             (fjoin (fconcat (ftext ",") (fline)) param-docs)))
         (constraints-part
           (when constraint-docs
             (fconcat
              (ftext "| ")
              (fjoin (fconcat (fline) (ftext "& ")) constraint-docs)))))
    (fgroup
     (fconcat
      (ftext open)
      (fnest 2
             (fconcat
              (fsoftline)
              params-part
              (when (and params-part constraints-part)
                (fline))
              constraints-part))
      (fsoftline)
      (ftext close))
     :id group-id)))

(defun fmt-implicit-header (parameters constraints &key group-id)
  (if (and (null parameters) (null constraints))
      (fempty)
      (fmt-constrained-header-doc "<" ">" parameters constraints :group-id group-id)))

(defun fmt-doc-breaks-p (doc)
  (not (null
        (position #\Newline
                  (render-fmt-doc doc *format-line-width*)))))

(defun fmt-node-has-doc-comment-p (node)
  (when node
    (some (lambda (comment)
            (member (getf comment :kind)
                    '(:doc-comment :module-doc-comment)))
          (gethash node (fmt-state-leading *fmt-state*)))))

(defun fmt-delimited-items-doc (items render-core separator)
  (let* ((comment-p (some #'fmt-subtree-has-comment-p items))
         (line-separator (if comment-p (fhardline) (fline)))
         (result (fempty)))
    (loop for tail on items
          for item = (first tail)
          for next = (second tail)
          for last-p = (null (rest tail))
          do (setf result
                   (fconcat
                    result
                    (fmt-item-doc
                     item
                     (funcall render-core item)
                     :suffix (unless last-p (ftext separator)))
                    (unless last-p
                      (if (and comment-p (fmt-node-has-doc-comment-p next))
                          (fconcat (fhardline) (fhardline))
                          line-separator)))))
    result))

(defun fmt-delimited-doc (open close items
                          &key (padding :space) (layout :fit)
                               (separator ",") render-core group-id
                               (hug-fence-p nil))
  (let ((render-core
          (or render-core
              (lambda (node)
                (fmt-node-core node 0 nil)))))
    (if (null items)
        (fconcat (ftext open) (ftext close))
        (let* ((expand-p (eq layout :expand))
               (edge (ecase padding
                       (:space (if expand-p (fhardline) (fline)))
                       (:tight (if expand-p (fhardline) (fsoftline)))
                       (:none nil)))
               (content
                 (fmt-delimited-items-doc items render-core separator))
               (doc
                 (fconcat
                  (ftext open)
                  (when hug-fence-p (fhug-fence))
                  (fnest 2 (fconcat edge content))
                  edge
                  (ftext close))))
          (if expand-p doc (fgroup doc :id group-id))))))

(defun fmt-block-doc (open close body &key (indent 2))
  (fconcat open
           (fnest indent (fconcat (fhardline) body))
           (fhardline)
           (ftext close)))

(defun fmt-prefix-body-doc (head body
                            &key (style :fit) (indent 2)
                                 force-break-p (group t))
  (let ((doc
          (ecase style
            (:inline
             (fconcat head (ftext " ") body))
            (:break
             (fconcat head
                      (fnest indent (fconcat (fhardline) body))))
            (:fit
             (fconcat head
                      (fnest indent
                             (fconcat (if force-break-p
                                          (fhardline)
                                          (fline))
                                      body)))))))
    (if (and group (eq style :fit))
        (fgroup doc)
        doc)))

;;;; AST rendering

(defun fmt-lambda-body-doc (body &key non-last)
  (fmt-node body
            (if (or non-last
                    (surface-branches-p body)
                    (surface-where-p body))
                10
                0)))

(defun fmt-hug-body-p (body)
  (or (surface-sequence-p body)
      (surface-combination-p body)
      (surface-combination-type-p body)
      (surface-record-update-p body)
      (surface-choice-p body)))

(defun fmt-body-style (body)
  (if (fmt-hug-body-p body) :inline :fit))

(defun fmt-grouped-body-lambda-doc (node implicit)
  (fmt-block-doc (fconcat implicit (ftext "("))
                 ")"
                 (fmt-node (surface-lambda-body node) 0)))

(defun fmt-parameter-bare-doc (parameter)
  (typecase parameter
    (surface-parameter
     (unless (surface-parameter-name parameter)
       (fmt-node (surface-parameter-annotation parameter) 21)))
    (surface-pattern-parameter
     (when (and (null (surface-pattern-parameter-annotation parameter))
                (let ((pattern (surface-pattern-parameter-pattern parameter)))
                  (or (surface-variable-pattern-p pattern)
                      (surface-wildcard-pattern-p pattern)
                      (surface-constructor-pattern-p pattern)
                      (surface-record-pattern-p pattern))))
       (fmt-node parameter 0)))))

(defun fmt-parameter-list-doc (parameters &key implicit-p result-annotation group-id)
  (let ((bare (when (and (= 1 (length parameters))
                         (not implicit-p)
                         (null result-annotation))
                (fmt-parameter-bare-doc (first parameters)))))
    (if bare
        bare
        (fmt-delimited-doc "(" ")" parameters
                           :padding :tight
                           :group-id group-id
                           :hug-fence-p t))))

(defun fmt-lambda-parameters-doc (node)
  (fmt-parameter-list-doc
   (surface-lambda-parameters node)
   :implicit-p (or (surface-lambda-implicit-parameters node)
                   (surface-lambda-implicit-constraints node))
   :result-annotation (surface-lambda-result-annotation node)))

(defun fmt-branch-chain-core (branches &key (layout :fit))
  (let* ((comment-p (some #'fmt-subtree-has-comment-p branches))
         (separator (if (or (eq layout :expand) comment-p)
                        (fhardline)
                        (fline)))
         (result (fempty)))
    (loop for tail on branches
          for branch = (first tail)
          for first-p = t then nil
          for non-last-p = (not (null (rest tail)))
          do (setf result
                   (fconcat
                    result
                    (unless first-p separator)
                    (fmt-item-doc
                     branch
                     (fmt-node-core
                      branch 0
                      (make-fmt-render-context
                       :non-last-p non-last-p))
                     :prefix (unless first-p (ftext "<| "))))))
    result))

(defun fmt-if-chain-doc (node)
  (let ((docs nil)
        (current node))
    (loop
      (let* ((condition (fmt-node (surface-if-condition current) 0))
             (then-node (surface-if-then-branch current))
             (else-node (surface-if-else-branch current))
             (prefix (if (null docs)
                         (fconcat (ftext "if ") condition (ftext " then"))
                         (fconcat (ftext "else if ") condition (ftext " then"))))
             (then-doc
               (fmt-prefix-body-doc
                prefix
                (fmt-node then-node 0)
                :style (fmt-body-style then-node)
                :indent 2
                :group nil))
             (separator (if (fmt-hug-body-p then-node)
                            (ftext " ")
                            (fline))))
        (push then-doc docs)
        (push separator docs)
        (if (surface-if-p else-node)
            (setf current else-node)
            (progn
              (push (fmt-prefix-body-doc
                     (ftext "else")
                     (fmt-node else-node 6)
                     :style (fmt-body-style else-node)
                     :indent 2
                     :group nil)
                    docs)
              (return)))))
    (fgroup (apply #'fconcat (nreverse docs)))))

(defun fmt-branch-block-doc (branches)
  (let ((result (fempty)))
    (loop for tail on branches
          for branch = (first tail)
          for first-p = t then nil
          for non-last-p = (not (null (rest tail)))
          do (setf result
                   (fconcat
                    result
                    (unless first-p (fhardline))
                    (fmt-item-doc
                     branch
                     (fmt-node-core branch 0 (make-fmt-render-context))
                     :suffix (when non-last-p (ftext ","))))))
    result))

(defun fmt-lambda-doc (node context)
  (let* ((implicit (fmt-implicit-header
                    (surface-lambda-implicit-parameters node)
                    (surface-lambda-implicit-constraints node)))
         (parameters (fmt-lambda-parameters-doc node))
         (result-annotation (surface-lambda-result-annotation node))
         (head
           (fconcat
            implicit
            parameters
            (when result-annotation
              (fconcat (ftext " -> ")
                       (fmt-node result-annotation 0)))
            (ftext " =>")))
         (body (surface-lambda-body node)))
    (if (surface-lambda-grouped-body-p node)
        (fmt-grouped-body-lambda-doc node implicit)
        (fmt-prefix-body-doc
         head
         (fconcat
          (fhug-fence)
          (fmt-lambda-body-doc
           body
           :non-last (fmt-render-context-non-last-p context)))
         :style (fmt-body-style body)
         :indent 2))))

(defun fmt-binding-doc (node)
  (let* ((name (surface-binding-name node))
         (annotation (surface-binding-annotation node))
         (value (surface-binding-value node))
         (operator (if (surface-binding-recursive-p node) "<-" "="))
         (head (if annotation
                   (fconcat (ftext name)
                            (ftext ": ")
                            (fmt-node annotation 0))
                   (ftext name)))
         (prefix (fconcat head (ftext (format nil " ~A" operator)))))
    (if (surface-branches-p value)
        (fmt-prefix-body-doc
         prefix
         (fconcat
          (fmt-leading-doc value)
          (fmt-branch-chain-core
           (surface-branches-branches value)
           :layout :fit)
          (fmt-trailing-doc value))
         :style :fit
         :indent 2
         :force-break-p (fmt-subtree-has-comment-p value))
        (fmt-prefix-body-doc
         prefix (fmt-node value 0) :style :inline))))

(defun fmt-constructor-pattern-body (node)
  (fconcat
   (ftext (surface-constructor-pattern-name node))
   (let ((arguments (surface-constructor-pattern-arguments node)))
     (when arguments
       (fmt-delimited-doc "(" ")" arguments :padding :tight)))
   (let ((proof-arguments (surface-constructor-pattern-proof-arguments node)))
     (when proof-arguments
       (fconcat
        (ftext " proof ")
        (fmt-delimited-doc "{" "}" proof-arguments :padding :space))))))

(defun fmt-export-shorthand-p (key)
  (and (surface-binding-p key)
       (null (surface-binding-annotation key))
       (not (surface-binding-recursive-p key))
       (surface-variable-p (surface-binding-value key))
       (string= (surface-binding-name key)
                (surface-variable-name (surface-binding-value key)))))

(defun fmt-export-combination-render-fn (key)
  (if (fmt-export-shorthand-p key)
      (ftext (surface-binding-name key))
      (fmt-node-core key 0 nil)))

(defun fmt-export-combination-doc (value)
  (let* ((keys (surface-combination-keys value))
         (expanded-p (notevery #'fmt-export-shorthand-p keys)))
    (fmt-delimited-doc
     "{" "}" keys
     :padding :space
     :layout (if expanded-p :expand :fit)
     :render-core #'fmt-export-combination-render-fn)))

(defun fmt-export-multiline-p (node)
  (and (surface-export-p node)
       (let ((value (surface-export-value node)))
         (and (surface-combination-p value)
              (or (notevery #'fmt-export-shorthand-p
                            (surface-combination-keys value))
                  (fmt-doc-breaks-p
                   (fconcat (ftext "export ")
                            (fmt-export-combination-doc value))))))))

(defun fmt-render (node &optional (context (make-fmt-render-context)))
  (etypecase node
    (surface-variable-pattern (ftext (surface-variable-pattern-name node)))
    (surface-wildcard-pattern (ftext "_"))
    (surface-constructor-pattern
     (fconcat
      (ftext "@")
      (fmt-constructor-pattern-body node)))
    (surface-named-pattern
     (fconcat
      (ftext (surface-named-pattern-name node))
      (ftext " @ ")
      (let ((pattern (surface-named-pattern-pattern node)))
        (cond
          ((surface-record-pattern-p pattern)
           (fmt-delimited-doc "{" "}" (surface-record-pattern-entries pattern)
                              :padding :space))
          ((surface-constructor-pattern-p pattern)
           (fmt-constructor-pattern-body pattern))
          (t (fmt-node pattern 80))))))
    (surface-record-pattern
     (fconcat
      (ftext "@")
      (fmt-delimited-doc "{" "}"
                         (surface-record-pattern-entries node)
                         :padding :space)))
    (surface-record-pattern-entry
     (let ((pattern-node (surface-record-pattern-entry-pattern node))
           (key (surface-record-pattern-entry-key node)))
       (if (and (surface-variable-pattern-p pattern-node)
                (string= (surface-variable-pattern-name pattern-node) key))
           (ftext key)
           (fconcat (fmt-node pattern-node 0)
                    (ftext " = ")
                    (ftext key)))))
    (surface-open-pattern
     (if (surface-open-pattern-name node)
         (ftext (format nil "~A @" (surface-open-pattern-name node)))
         (ftext "@")))
    (surface-variable
     (ftext (surface-variable-name node)))
    (surface-literal
     (ftext (surface-literal-lexeme node)))
    (surface-hole
     (ftext (if (surface-hole-name node)
                (format nil "?~A" (surface-hole-name node))
                "?")))
    (surface-impossible (ftext "impossible"))
    (surface-section
     (fconcat (ftext "`") (fmt-node (surface-section-body node) 0) (ftext "`")))
    (surface-projection
     (fconcat
      (fmt-node (surface-projection-object node) 80)
      (ftext ".")
      (ftext (surface-projection-key node))))
    (surface-application
     (fconcat
      (fmt-node (surface-application-function node) 80)
      (fmt-delimited-doc "(" ")"
                         (surface-application-arguments node)
                         :padding :tight
                         :hug-fence-p t)))
    (surface-rewrite-block
     (fmt-delimited-doc "rewrite {" "}"
                        (surface-rewrite-block-items node)
                        :padding :space))
    (surface-implicit-application
     (fconcat
      (fmt-node (surface-implicit-application-function node) 80)
      (fmt-delimited-doc "<" ">"
                         (surface-implicit-application-arguments node)
                         :padding :tight)))
    (surface-prefix
     (fconcat
      (ftext (surface-prefix-operator node))
      (fmt-node (surface-prefix-operand node) 71)))
    (surface-infix
     (let* ((operator (surface-infix-operator node))
            (precedence (fmt-infix-precedence operator))
            (left (surface-infix-left node))
            (right (surface-infix-right node)))
       (cond
         ((and (string= operator "|>")
               (surface-branches-p right))
          (fmt-block-doc
           (fconcat (fmt-node left precedence) (ftext " |> ("))
           ")"
           (fmt-branch-chain-core
            (surface-branches-branches right)
            :layout :expand)))
         ((and (string= operator "|>")
               (surface-lambda-p right))
          (fgroup
           (fconcat
            (fmt-node left precedence)
            (ftext " |> (")
            (fnest 2
                   (fconcat
                    (fsoftline)
                    (fmt-node right 0)))
            (fsoftline)
            (ftext ")"))))
         (t
          (fgroup (fmt-infix-chain-doc node precedence))))))
    (surface-as
     (fconcat
      (fmt-node (surface-as-expression node) 70)
      (ftext " as ")
      (fmt-node (surface-as-type node) 71)))
    (surface-if
     (fmt-if-chain-doc node))
    (surface-lambda
     (fmt-lambda-doc node context))
    (surface-function-type
     (let* ((implicit-gid (gensym "FN-IMPLICIT-"))
            (params-gid (gensym "FN-PARAMS-"))
            (implicit (fmt-implicit-header
                       (surface-function-type-implicit-parameters node)
                       (surface-function-type-implicit-constraints node)
                       :group-id implicit-gid))
            (parameter-doc
              (fmt-parameter-list-doc
               (surface-function-type-parameters node)
               :implicit-p (or (surface-function-type-implicit-parameters node)
                               (surface-function-type-implicit-constraints node))
               :group-id params-gid))
            (result-node (surface-function-type-result node))
            (result (fmt-node result-node 0)))
       (if (fmt-hug-body-p result-node)
           (fconcat implicit parameter-doc (ftext " -> ") result)
           (fgroup
            (fconcat
             implicit
             parameter-doc
             (ftext " ->")
             (fnest 2
                    (fconcat
                     (fif-break
                      (ftext " ")
                      (fif-break (ftext " ") (fline) implicit-gid)
                      params-gid)
                     result)))))))
    (surface-pattern-parameter
     (let ((annotation (surface-pattern-parameter-annotation node)))
       (if annotation
           (fconcat (fmt-node (surface-pattern-parameter-pattern node) 0)
                    (ftext ": ")
                    (fmt-node annotation 0))
           (fmt-node (surface-pattern-parameter-pattern node) 0))))
    (surface-parameter
     (let ((name (surface-parameter-name node))
           (annotation (surface-parameter-annotation node)))
       (if name
           (fconcat (ftext name) (ftext ": ") (fmt-node annotation 0))
           (fmt-node annotation 0))))
    (surface-do
     (fmt-block-doc
      (fconcat
       (ftext "do (")
       (fjoin (ftext ", ")
              (mapcar (lambda (token)
                        (ftext (surface-do-token-name token)))
                      (surface-do-tokens node)))
       (ftext ") {"))
      "}"
      (fmt-node (surface-do-body node) 0)))
    (surface-match
     (fmt-block-doc
      (fconcat
       (ftext "match ")
       (fmt-delimited-doc "(" ")" (surface-match-scrutinees node)
                          :padding :tight)
       (ftext " {"))
      "}"
      (fmt-branch-block-doc (surface-match-branches node))))
    (surface-let
     (let* ((pattern (fmt-node (surface-let-pattern node) 0))
            (value-node (surface-let-value node))
            (value (fmt-node value-node 0))
            (else-branch (surface-let-else-branch node))
            (body (fmt-node (surface-let-body node) 6))
            (head
              (fgroup
               (fconcat
                (ftext (if (surface-let-threaded-p node) "let! " "let "))
                pattern
                (ftext " = ")
                value
                (when else-branch
                  (fnest 2
                         (fconcat
                          (fline)
                          (ftext (if (surface-let-else-handler-p node)
                                     "else! "
                                     "else "))
                          (fmt-node else-branch 0))))
                (ftext " in")))))
       (fmt-prefix-body-doc head body :style :break :indent 0)))
    (surface-where
     (fconcat
      (fmt-node (surface-where-body node) 0)
      (ftext " where ")
      (fmt-node (surface-where-target node) 0)))
    (surface-pattern-binding
     (fmt-prefix-body-doc
      (fconcat (fmt-node (surface-pattern-binding-pattern node) 0)
               (ftext " ="))
      (fmt-node (surface-pattern-binding-value node) 0)
      :style :inline))
    (surface-binding
     (fmt-binding-doc node))
    (surface-signature
     (fconcat (ftext (surface-signature-name node))
              (ftext ": ")
              (fmt-node (surface-signature-annotation node) 0)))
    (surface-oracle
     (let ((annotation (surface-oracle-annotation node)))
       (if (and annotation (not (surface-oracle-separated-p node)))
           (fgroup
            (fconcat (ftext (surface-oracle-name node))
                     (ftext ": ")
                     (fmt-node annotation 0)
                     (ftext " = oracle")))
           (fconcat (ftext (surface-oracle-name node))
                    (ftext " = oracle")))))
    (surface-import
     (fconcat (ftext "import(")
              (ftext (fmt-string-literal (surface-import-path node)))
              (ftext ")")))
    (surface-import-impl
     (fconcat (ftext "import impl ")
              (ftext (fmt-string-literal (surface-import-impl-path node)))))
    (surface-export
     (let ((value (surface-export-value node)))
       (if (surface-combination-p value)
           (fconcat (ftext "export ")
                    (fmt-export-combination-doc value))
           (fconcat (ftext "export ") (fmt-node value 0)))))
    (surface-export-impl
     (if (surface-export-impl-path node)
         (fconcat (ftext "export impl ")
                  (ftext (fmt-string-literal (surface-export-impl-path node))))
         (fconcat
          (ftext "export impl ")
          (fmt-delimited-doc "{" "}" (surface-export-impl-items node)
                             :padding :space))))
    (surface-export-instance
     (let* ((header (fmt-implicit-header
                     (surface-export-instance-implicit-parameters node)
                     (surface-export-instance-implicit-constraints node)))
            (head (fmt-node (surface-export-instance-head node) 0))
            (header-width (fmt-doc-flat-width header 100000)))
       (fconcat header
                (when (and header-width (plusp header-width))
                  (ftext " "))
                head)))
    (surface-instance-binding
     (let* ((implementation (surface-instance-binding-implementation node))
            (header (fmt-implicit-header
                     (surface-impl-implicit-parameters implementation)
                     (surface-impl-implicit-constraints implementation)))
            (header-width (fmt-doc-flat-width header 100000))
            (body (surface-impl-body implementation)))
       (fmt-prefix-body-doc
        (fconcat (ftext "impl ")
                 (when (and header-width (plusp header-width))
                   (fconcat header (ftext " ")))
                 (fmt-node (surface-instance-binding-head node) 0)
                 (ftext " ="))
        (if (surface-combination-p body)
            (fmt-comment-wrap
             body
             (fmt-delimited-doc
              "{" "}"
              (surface-combination-keys body)
              :padding :space
              :layout :expand))
            (fmt-node body 0))
        :style :inline)))
    (surface-proof-clause
     (ecase (surface-proof-clause-kind node)
       (:ensures
        (fconcat
         (ftext "ensures")
         (when (surface-proof-clause-result-name node)
           (fconcat (ftext " (")
                    (ftext (surface-proof-clause-result-name node))
                    (ftext ")")))
         (ftext ": ")
         (fmt-node (surface-proof-clause-proposition node) 0)
         (when (surface-proof-clause-value node)
           (fconcat (ftext " = ")
                    (fmt-node (surface-proof-clause-value node) 0)))))
       (:acc
        (fconcat (ftext "acc = ")
                 (fmt-node (surface-proof-clause-value node) 0)))
       (:decreases
        (fconcat (ftext "decreases = ")
                 (fmt-node (surface-proof-clause-value node) 0)))))
    (surface-proof-block
     (let* ((clauses (surface-proof-block-clauses node))
            (where-items (surface-proof-block-where-items node))
            (body-doc
              (fconcat
               (ftext "proof ")
               (ftext (surface-proof-block-target-name node))
               (ftext " = ")
               (fmt-delimited-doc "{" "}" clauses
                                  :padding :space
                                  :layout :expand))))
       (if where-items
           (fconcat
            body-doc
            (ftext " where {")
            (fconcat
             (fnest 2
                    (fconcat
                     (fhardline)
                     (fmt-stack-doc
                      where-items
                      :render (lambda (item)
                                (fmt-node item 0))
                      :separator #'fmt-program-separator-doc)))
             (fhardline)
             (ftext "}")))
           body-doc)))
    (surface-mutual
     (fconcat
      (ftext "mutual ")
      (fmt-delimited-doc "{" "}" (surface-mutual-items node)
                         :padding :space)))
    (surface-interface
     (let* ((parameters (surface-interface-parameters node))
            (constraints (surface-interface-constraints node)))
       (fconcat
        (ftext "interface ")
        (fmt-constrained-header-doc "(" ")" parameters constraints)
        (ftext " => ")
        (fmt-node (surface-interface-body node) 0))))
    (surface-impl
     (fconcat (ftext "impl ")
              (let* ((header (fmt-implicit-header
                              (surface-impl-implicit-parameters node)
                              (surface-impl-implicit-constraints node)))
                     (width (fmt-doc-flat-width header 100000)))
                (when (and width (plusp width))
                  (fconcat header (ftext " "))))
              (let ((body (surface-impl-body node)))
                (if (surface-combination-p body)
                    (fmt-comment-wrap
                     body
                     (fmt-delimited-doc
                      "{" "}"
                      (surface-combination-keys body)
                      :padding :space
                      :layout :expand))
                    (fmt-node body 0)))))
    (surface-combination
     (fmt-delimited-doc "{" "}" (surface-combination-keys node)
                        :padding :space :hug-fence-p t))
    (surface-record-update
     (let* ((base (surface-record-update-base node))
            (items (cons base (surface-record-update-updates node))))
       (fmt-delimited-doc
        "{" "}" items
        :padding :space
        :hug-fence-p t
        :render-core
        (lambda (item)
          (if (eq item base)
              (fconcat (ftext "...")
                       (fmt-node-core item 0 nil))
              (fmt-node-core item 0 nil))))))
    (surface-combination-type
     (fmt-delimited-doc "{" "}" (surface-combination-type-keys node)
                        :padding :space :hug-fence-p t))
    (surface-newtype
     (fconcat (ftext "newtype ") (fmt-node (surface-newtype-type node) 80)))
    (surface-total
     (fconcat (ftext "total ") (fmt-node (surface-total-type node) 80)))
    (surface-multiplicity
     (fconcat (ftext (surface-multiplicity-kind node))
              (ftext " ")
              (fmt-node (surface-multiplicity-type node) 80)))
    (surface-choice
     (let ((constructors (surface-choice-constructors node)))
       (fconcat
        (ftext "choice ")
        (fmt-delimited-doc
         "{" "}" constructors
         :padding :space
         :layout (if (>= (length constructors) 3) :expand :fit)))))
    (surface-constructor
     (fconcat
      (when (surface-constructor-unique-p node)
        (ftext "newtype "))
      (ftext (surface-constructor-name node))
      (let ((payloads (surface-constructor-payload-types node))
            (names (surface-constructor-payload-names node)))
        (when payloads
          (if (some #'identity names)
              (let ((params
                      (loop for payload in payloads
                            for index from 0
                            for name = (and (< index (length names))
                                            (nth index names))
                            collect (make-surface-parameter
                                     :name name
                                     :annotation payload
                                     :span (surface-span payload)))))
                (fmt-delimited-doc "(" ")" params :padding :tight))
              (fmt-delimited-doc "(" ")" payloads :padding :tight))))
      (let ((proof-types (surface-constructor-proof-types node)))
        (when proof-types
          (fconcat
           (ftext " proof ")
           (fmt-delimited-doc "{" "}" proof-types :padding :space))))))
    (surface-sequence
     (fmt-delimited-doc "[" "]" (surface-sequence-elements node)
                        :padding :tight :hug-fence-p t))
    (surface-branches
     (if (surface-branches-block-p node)
         (fmt-block-doc
          (ftext "{")
          "}"
          (fmt-branch-block-doc (surface-branches-branches node)))
         (fmt-branch-chain-core (surface-branches-branches node)
                                :layout :expand)))))

(defun fmt-import-binding-p (item)
  (cond
    ((surface-pattern-binding-p item)
     (surface-import-p (surface-pattern-binding-value item)))
    ((surface-binding-p item)
     (surface-import-p (surface-binding-value item)))
    (t nil)))

(defun fmt-program-item-group (item)
  (cond
    ((or (surface-import-p item)
         (surface-import-impl-p item)
         (fmt-import-binding-p item))
     :import)
    ((or (surface-export-p item)
         (surface-export-impl-p item))
     :export)
    (t nil)))

(defun fmt-program-signature-pair-p (previous current)
  (and (surface-signature-p previous)
       (or (and (surface-binding-p current)
                (string= (surface-signature-name previous)
                         (surface-binding-name current)))
           (and (surface-oracle-p current)
                (string= (surface-signature-name previous)
                         (surface-oracle-name current))))))

(defun fmt-program-same-group-p (previous current)
  (let ((previous-group (fmt-program-item-group previous))
        (current-group (fmt-program-item-group current)))
    (and previous-group
         current-group
         (eq previous-group current-group)
         (not (and (surface-export-impl-p current)
                   (fmt-export-multiline-p previous))))))

(defun fmt-program-adjacent-p (previous current)
  (or (fmt-program-signature-pair-p previous current)
      (fmt-program-same-group-p previous current)))

(defun fmt-program-separator-doc (previous current)
  (if (fmt-program-adjacent-p previous current)
      (fhardline)
      (fconcat (fhardline) (fhardline))))

(defun fmt-stack-doc (items &key render separator)
  (let ((doc (fempty))
        (previous nil)
        (first-p t))
    (dolist (item items doc)
      (unless first-p
        (setf doc (fconcat doc (funcall separator previous item))))
      (setf doc (fconcat doc (funcall render item))
            previous item
            first-p nil))))

(defun fmt-toplevel-mutual-doc (node)
  (let ((items (surface-mutual-items node)))
    (fmt-item-doc
     node
     (if (null items)
         (ftext "mutual {}")
         (fconcat
          (ftext "mutual {")
          (fnest 2
                 (fconcat
                  (fhardline)
                  (fmt-stack-doc
                   items
                   :render (lambda (item) (fmt-node item 0))
                   :separator #'fmt-program-separator-doc)))
          (fhardline)
          (ftext "}"))))))

(defun fmt-program-doc (program)
  (let* ((items (surface-program-items program))
         (doc
           (fmt-stack-doc
            items
            :render (lambda (item)
                      (if (surface-mutual-p item)
                          (fmt-toplevel-mutual-doc item)
                          (fmt-node item 0)))
            :separator #'fmt-program-separator-doc))
         (first-p (null items)))
    (dolist (comment (fmt-state-tail *fmt-state*) doc)
      (unless first-p
        (setf doc (fconcat doc (fhardline))))
      (setf doc (fconcat doc (fmt-comment-doc comment))
            first-p nil))))

(defun fmt-format-program (program comments)
  (let ((*fmt-state* (make-fmt-state)))
    (fmt-attach-comments program comments *fmt-state*)
    (let ((text (render-fmt-doc
                 (fconcat (fmt-program-doc program) (fhardline))
                 *format-line-width*)))
      (if (zerop (length (string-left-trim '(#\Newline) text)))
          ""
          text))))

(defun format-source (source)
  (let ((*diagnostic-source* source))
    (handler-case
        (let* ((program (parse-program-raw source))
               (comments (nth-value 1 (tokenize-for-format source))))
          (fmt-format-program program comments))
      (lexer-error (condition)
        (lexer-error->diagnostic condition))
      (parser-error (condition)
        (parser-error->diagnostic condition)))))
