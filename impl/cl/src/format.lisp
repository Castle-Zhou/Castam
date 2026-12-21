(in-package #:castam)

(defparameter *format-line-width* 80)

;;;; Doc layout engine

(defstruct fmt-text text)
(defstruct fmt-line)
(defstruct fmt-softline)
(defstruct fmt-hardline)
(defstruct fmt-concat parts)
(defstruct fmt-nest amount doc)
(defstruct fmt-group doc)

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

(defun fgroup (doc)
  (make-fmt-group :doc doc))

(defun fjoin (separator docs)
  (if (null docs)
      (fempty)
      (let ((result (first docs)))
        (dolist (doc (rest docs) result)
          (setf result (fconcat result separator doc))))))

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
                 (t nil))))
      (walk doc)
      (when (>= remaining 0)
        (- limit remaining)))))

(defun render-fmt-doc (doc width)
  (let ((output (make-string-output-stream))
        (col 0)
        (pending-indent nil))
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
                             (child-mode
                               (if (eq mode :flat)
                                   :flat
                                   (let ((flat-width
                                           (fmt-doc-flat-width
                                            child (max 0 (- width col)))))
                                     (if flat-width :flat :break)))))
                        (push (list indent child-mode child) stack)))))))
      (get-output-stream-string output))))

;;;; Comment attachment

(defvar *fmt-leading-comments* nil)
(defvar *fmt-trailing-comments* nil)
(defvar *fmt-tail-comments* nil)
(defvar *fmt-comment-presence-cache* nil)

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

(defun fmt-attach-comments (program comments)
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
    (setf *fmt-leading-comments* leading
          *fmt-trailing-comments* trailing
          *fmt-tail-comments* (nreverse tail)
          *fmt-comment-presence-cache* (make-hash-table :test #'eq))))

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
         (indent-count (max 0 (1- (or (getf comment :start-column) 1)))))
    (if (null (rest lines))
        (ftext (first lines))
        (fconcat
         (ftext (first lines))
         (loop for line in (rest lines)
               collect (fhardline)
               collect (ftext (fmt-strip-comment-indent line indent-count)))))))

(defun fmt-leading-doc (node)
  (let ((comments (gethash node *fmt-leading-comments*)))
    (if (null comments)
        (fempty)
        (let* ((last-comment (car (last comments)))
               (end-line (getf last-comment :end-line))
               (node-start (fmt-node-start-pos node)))
          (fconcat
           (loop for comment in comments
                 collect (fconcat (fmt-comment-doc comment) (fhardline)))
           (when (and end-line node-start
                      (> (first node-start) (1+ end-line)))
             (fhardline)))))))

(defun fmt-trailing-doc (node)
  (let ((entries (gethash node *fmt-trailing-comments*)))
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
  (multiple-value-bind (cached found-p)
      (gethash node *fmt-comment-presence-cache*)
    (if found-p
        cached
        (labels ((value-has-comment-p (value)
                   (cond
                     ((null value) nil)
                     ((typep value 'span) nil)
                     ((typep value 'structure-object)
                      (or (not (null (gethash value *fmt-leading-comments*)))
                          (not (null (gethash value *fmt-trailing-comments*)))
                          (when (not (typep value 'surface-program))
                            (loop for slot in (sb-mop:class-slots (class-of value))
                                  for name = (sb-mop:slot-definition-name slot)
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
            (setf (gethash node *fmt-comment-presence-cache*) result)
            result)))))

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

(defun fmt-node-precedence (node)
  (etypecase node
    (surface-branches 5)
    (surface-where 5)
    (surface-lambda 10)
    (surface-function-type 20)
    (surface-if 0)
    (surface-do 0)
    (surface-let 0)
    (surface-infix (fmt-infix-precedence (surface-infix-operator node)))
    (surface-prefix 70)
    (surface-as 70)
    (surface-multiplicity 70)
    (surface-total 70)
    (surface-projection 80)
    (surface-application 80)
    (surface-implicit-application 80)
    (t 100)))

(defun fmt-node (node &optional (min-precedence 0))
  (let* ((doc (fmt-render node))
         (wrapped (if (< (fmt-node-precedence node) min-precedence)
                      (fconcat (ftext "(") doc (ftext ")"))
                      doc)))
    (fmt-comment-wrap node wrapped)))

(defun fmt-node-text (node &optional (min-precedence 0))
  (render-fmt-doc (fmt-node node min-precedence) 100000))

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

(defun fmt-implicit-header (parameters constraints)
  (if (and (null parameters) (null constraints))
      (fempty)
      (fconcat
       (ftext "<")
       (fjoin (ftext ", ")
              (mapcar (lambda (parameter)
                        (fmt-node parameter 0))
                      parameters))
       (when constraints
         (fconcat
          (ftext " | ")
          (fjoin (ftext " & ")
                 (mapcar (lambda (constraint)
                           (fmt-node constraint 0))
                         constraints))))
       (ftext ">"))))

(defun fmt-brace-list (items &key prefix render-fn)
  (let ((body
          (if (null items)
              (ftext "{}")
              (fgroup
               (fconcat
                (ftext "{")
                (fnest 2 (fconcat (fline)
                                  (fmt-comma-list items render-fn)))
                (fline)
                (ftext "}"))))))
    (if prefix
        (fconcat (ftext prefix) body)
        body)))

(defun fmt-multiline-brace-list (items &key render-fn)
  (if (null items)
      (ftext "{}")
      (fconcat
       (ftext "{")
       (fnest 2 (fconcat (fhardline)
                         (fmt-comma-list items render-fn)))
       (fhardline)
       (ftext "}"))))

(defun fmt-bracket-list (items)
  (if (null items)
      (ftext "[]")
      (fgroup
       (fconcat
        (ftext "[")
        (fnest 2 (fconcat (fsoftline) (fmt-comma-list items)))
        (fsoftline)
        (ftext "]")))))

(defun fmt-paren-list (items)
  (if (null items)
      (ftext "()")
      (fgroup
       (fconcat
        (ftext "(")
        (fnest 2 (fconcat (fsoftline) (fmt-comma-list items)))
        (fsoftline)
        (ftext ")")))))

(defun fmt-angle-list (items)
  (if (null items)
      (ftext "<>")
      (fgroup
       (fconcat
        (ftext "<")
        (fmt-comma-list items)
        (ftext ">")))))

(defun fmt-comma-list (nodes &optional (render-fn nil))
  (let* ((render-fn (or render-fn (lambda (node) (fmt-render node))))
         (has-comments (some #'fmt-subtree-has-comment-p nodes))
         (separator (if has-comments (fhardline) (fline)))
         (last-index (1- (length nodes)))
         (result (fempty)))
    (loop for node in nodes
          for index from 0
          do (let ((leading (fmt-leading-doc node))
                   (core (funcall render-fn node))
                   (trailing (fmt-trailing-doc node))
                   (last-p (= index last-index)))
               (setf result
                     (fconcat result
                              leading
                              core
                              (unless last-p (ftext ","))
                              trailing
                              (unless last-p separator)))))
    result))

(defun fmt-doc-flat-string (doc)
  (render-fmt-doc (fgroup doc) 100000))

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
      (surface-choice-p body)))

(defun fmt-lambda-head-body-doc (head body &key non-last)
  (let ((body-doc (fmt-lambda-body-doc body :non-last non-last)))
    (if (fmt-hug-body-p body)
        (fconcat head (ftext " ") body-doc)
        (fconcat head
                 (fnest 2 (fconcat (fline) body-doc))))))

(defun fmt-grouped-body-lambda-doc (node implicit)
  (fconcat implicit
           (ftext "(")
           (fnest 2 (fconcat (fhardline)
                             (fmt-node (surface-lambda-body node) 0)))
           (fhardline)
           (ftext ")")))

(defun fmt-parameter-bare-doc (parameter)
  (typecase parameter
    (surface-parameter
     (unless (surface-parameter-name parameter)
       (fmt-node (surface-parameter-annotation parameter) 21)))
    (surface-pattern-parameter
     (when (and (null (surface-pattern-parameter-annotation parameter))
                (let ((pattern (surface-pattern-parameter-pattern parameter)))
                  (or (surface-variable-pattern-p pattern)
                      (surface-wildcard-pattern-p pattern))))
       (fmt-node parameter 0)))))

(defun fmt-parameter-list-doc (parameters &key implicit-p result-annotation)
  (let ((bare (when (and (= 1 (length parameters))
                         (not implicit-p)
                         (null result-annotation))
                (fmt-parameter-bare-doc (first parameters)))))
    (if bare bare (fmt-paren-list parameters))))

(defun fmt-lambda-parameters-doc (node)
  (fmt-parameter-list-doc
   (surface-lambda-parameters node)
   :implicit-p (or (surface-lambda-implicit-parameters node)
                   (surface-lambda-implicit-constraints node))
   :result-annotation (surface-lambda-result-annotation node)))

(defun fmt-branch-lambda-doc (branch &key non-last)
  (let* ((implicit (fmt-implicit-header
                    (surface-lambda-implicit-parameters branch)
                    (surface-lambda-implicit-constraints branch)))
         (parameters
           (fmt-lambda-parameters-doc branch))
         (result-annotation (surface-lambda-result-annotation branch))
         (head
           (fconcat
            implicit
            parameters
            (when result-annotation
              (fconcat (ftext " -> ")
                       (fmt-node result-annotation 0)))
            (ftext " =>"))))
    (if (surface-lambda-grouped-body-p branch)
        (fmt-grouped-body-lambda-doc branch implicit)
        (fgroup
         (fmt-lambda-head-body-doc
          head
          (surface-lambda-body branch)
          :non-last non-last)))))

(defun fmt-branches-chain-doc (branches)
  (if (null branches)
      (fempty)
      (fconcat
       (fmt-branch-lambda-doc (first branches)
                              :non-last (not (null (rest branches))))
       (loop for tail on (rest branches)
             for branch = (first tail)
             collect (fconcat
                      (fhardline)
                      (ftext "<| ")
                      (fmt-branch-lambda-doc
                       branch
                       :non-last (not (null (rest tail)))))))))

(defun fmt-branches-binding-doc (prefix value branch-indent)
  (let* ((branches (surface-branches-branches value))
         (rest-p (not (null (rest branches))))
         (comment-p (fmt-subtree-has-comment-p value))
         (separator (if comment-p (fhardline) (fline))))
    (if (null branches)
        (fconcat prefix (fmt-leading-doc value) (fmt-trailing-doc value))
        (fgroup
         (fconcat
          prefix
          (fmt-leading-doc value)
          (fnest branch-indent
            (fconcat
             separator
             (fmt-branch-lambda-doc (first branches)
                                    :non-last rest-p)
             (if rest-p
                 (fconcat
                  (fmt-trailing-doc value)
                  (loop for tail on (rest branches)
                        for branch = (first tail)
                        collect (fconcat
                                 separator
                                 (fmt-leading-doc branch)
                                 (ftext "<| ")
                                 (fmt-branch-lambda-doc
                                  branch
                                  :non-last (not (null (rest tail))))
                                 (fmt-trailing-doc branch))))
                 (fmt-trailing-doc value)))))))))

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
         (branch-indent 2)
         (prefix (fconcat head (ftext (format nil " ~A" operator)))))
    (if (surface-branches-p value)
        (fmt-branches-binding-doc prefix value branch-indent)
        (fconcat prefix (ftext " ") (fmt-node value 0)))))

(defun fmt-constructor-pattern-body (node)
  (fconcat
   (ftext (surface-constructor-pattern-name node))
   (let ((arguments (surface-constructor-pattern-arguments node)))
     (when arguments
       (fmt-paren-list arguments)))))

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
      (fmt-render key)))

(defun fmt-export-combination-doc (value)
  (let* ((keys (surface-combination-keys value))
         (render-fn #'fmt-export-combination-render-fn))
    (if (every #'fmt-export-shorthand-p keys)
        (fmt-brace-list keys :render-fn render-fn)
        (fmt-multiline-brace-list keys :render-fn render-fn))))

(defun fmt-export-multiline-p (node)
  (and (surface-export-p node)
       (let ((value (surface-export-value node)))
         (and (surface-combination-p value)
              (or (notevery #'fmt-export-shorthand-p
                            (surface-combination-keys value))
                  (not (null
                        (position
                         #\Newline
                         (render-fmt-doc
                          (fconcat (ftext "export ")
                                   (fmt-export-combination-doc value))
                          *format-line-width*)))))))))

(defun fmt-render (node)
  (etypecase node
    (surface-program
     (let ((items (surface-program-items node)))
       (fjoin (fconcat (fhardline) (fhardline))
              (mapcar (lambda (item) (fmt-node item 0)) items))))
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
           (fmt-brace-list (surface-record-pattern-entries pattern)))
          ((surface-constructor-pattern-p pattern)
           (fmt-constructor-pattern-body pattern))
          (t (fmt-node pattern 80))))))
    (surface-record-pattern
     (fconcat
      (ftext "@")
      (fmt-brace-list
       (surface-record-pattern-entries node))))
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
      (fmt-paren-list (surface-application-arguments node))))
    (surface-implicit-application
     (fconcat
      (fmt-node (surface-implicit-application-function node) 80)
      (fmt-angle-list (surface-implicit-application-arguments node))))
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
          (fconcat
           (fmt-node left precedence)
           (ftext " |> (")
           (fnest 2
                  (fconcat
                   (fhardline)
                   (fmt-branches-chain-doc (surface-branches-branches right))))
           (fhardline)
           (ftext ")")))
         ((and (string= operator "|>")
               (surface-lambda-p right))
          (fgroup
           (fconcat
            (fmt-node left precedence)
            (ftext " |> (")
            (fnest 2
                   (fconcat
                    (fsoftline)
                    (fmt-branch-lambda-doc right)))
            (fsoftline)
            (ftext ")"))))
         (t
          (fconcat
           (fmt-node left precedence)
           (ftext (format nil " ~A " operator))
           (fmt-node right (1+ precedence)))))))
    (surface-as
     (fconcat
      (fmt-node (surface-as-expression node) 70)
      (ftext " as ")
      (fmt-node (surface-as-type node) 71)))
    (surface-if
     (let* ((condition (fmt-node (surface-if-condition node) 0))
            (then-node (surface-if-then-branch node))
            (else-node (surface-if-else-branch node))
            (then-doc
              (fconcat
               (ftext "if ")
               condition
               (ftext " then")
               (if (fmt-hug-body-p then-node)
                   (fconcat (ftext " ") (fmt-node then-node 0))
                   (fnest 2 (fconcat (fline)
                                     (fmt-node then-node 0))))))
            (separator (if (fmt-hug-body-p then-node)
                           (ftext " ")
                           (fline)))
            (else-doc
              (cond
                ((surface-if-p else-node)
                 (fconcat (ftext "else ")
                          (fmt-node else-node 0)))
                ((fmt-hug-body-p else-node)
                 (fconcat (ftext "else ")
                          (fmt-node else-node 0)))
                (t
                 (fconcat (ftext "else")
                          (fnest 2 (fconcat (fline)
                                            (fmt-node else-node 0))))))))
       (fgroup (fconcat then-doc separator else-doc))))
    (surface-lambda
     (let ((implicit (fmt-implicit-header
                      (surface-lambda-implicit-parameters node)
                      (surface-lambda-implicit-constraints node)))
           (parameters (fmt-lambda-parameters-doc node))
           (result-annotation (surface-lambda-result-annotation node)))
       (if (surface-lambda-grouped-body-p node)
           (fmt-grouped-body-lambda-doc node implicit)
           (fgroup
            (fmt-lambda-head-body-doc
             (fconcat
              implicit
              parameters
              (when result-annotation
                (fconcat (ftext " -> ")
                         (fmt-node result-annotation 0)))
              (ftext " =>"))
             (surface-lambda-body node))))))
    (surface-function-type
     (let* ((implicit (fmt-implicit-header
                       (surface-function-type-implicit-parameters node)
                       (surface-function-type-implicit-constraints node)))
            (parameter-doc
              (fmt-parameter-list-doc
               (surface-function-type-parameters node)
               :implicit-p (or (surface-function-type-implicit-parameters node)
                               (surface-function-type-implicit-constraints node))))
            (result (fmt-node (surface-function-type-result node) 0)))
       (fgroup
        (fconcat implicit parameter-doc
                 (ftext " ->")
                 (fnest 2 (fconcat (fline) result))))))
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
     (fconcat
      (ftext "do (")
      (fjoin (ftext ", ")
             (mapcar (lambda (token)
                       (ftext (surface-do-token-name token)))
                     (surface-do-tokens node)))
      (ftext ") {")
      (fnest 2 (fconcat (fhardline)
                        (fmt-node (surface-do-body node) 0)))
      (fhardline)
      (ftext "}")))
    (surface-let
     (let ((pattern (fmt-node (surface-let-pattern node) 0))
           (value (fmt-node (surface-let-value node) 0))
           (else-branch (surface-let-else-branch node))
           (body (fmt-node (surface-let-body node) 0)))
       (fconcat
        (ftext (if (surface-let-threaded-p node) "let! " "let "))
        pattern
        (ftext " = ")
        value
        (when else-branch
          (fconcat
           (ftext (if (surface-let-else-handler-p node)
                      " else! "
                      " else "))
           (fmt-node else-branch 0)))
        (ftext " in")
        (fhardline)
        body)))
    (surface-where
     (fconcat
      (fmt-node (surface-where-body node) 0)
      (ftext " where ")
      (fmt-node (surface-where-target node) 0)))
    (surface-pattern-binding
     (fconcat (fmt-node (surface-pattern-binding-pattern node) 0)
              (ftext " = ")
              (fmt-node (surface-pattern-binding-value node) 0)))
    (surface-binding
     (fmt-binding-doc node))
    (surface-signature
     (fconcat (ftext (surface-signature-name node))
              (ftext ": ")
              (fmt-node (surface-signature-annotation node) 0)))
    (surface-oracle
     (fconcat (ftext "oracle ")
              (ftext (surface-oracle-name node))
              (ftext ": ")
              (fmt-node (surface-oracle-annotation node) 0)))
    (surface-import
     (fconcat (ftext "import(")
              (ftext (fmt-string-literal (surface-import-path node)))
              (ftext ")")))
    (surface-import-impl
     (fconcat (ftext "importImpl ")
              (ftext (fmt-string-literal (surface-import-impl-path node)))))
    (surface-export
     (let ((value (surface-export-value node)))
       (if (surface-combination-p value)
           (fconcat (ftext "export ")
                    (fmt-export-combination-doc value))
           (fconcat (ftext "export ") (fmt-node value 0)))))
    (surface-export-impl
     (if (surface-export-impl-path node)
         (fconcat (ftext "exportImpl ")
                  (ftext (fmt-string-literal (surface-export-impl-path node))))
         (fconcat
          (ftext "exportImpl ")
          (fmt-brace-list (surface-export-impl-items node)))))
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
     (fconcat (fmt-node (surface-instance-binding-head node) 0)
              (ftext " = ")
              (fmt-node (surface-instance-binding-implementation node) 0)))
    (surface-namespace
     (fconcat (fmt-node (surface-namespace-target node) 0)
              (ftext " ")
              (fmt-node (surface-namespace-body node) 0)))
    (surface-mutual
     (fconcat (ftext "mutual ")
              (fmt-brace-list (surface-mutual-items node))))
    (surface-interface
     (let* ((parameters (surface-interface-parameters node))
            (constraints (surface-interface-constraints node)))
       (fconcat
        (ftext "interface (")
        (fjoin (ftext ", ") (mapcar (lambda (parameter) (fmt-node parameter 0)) parameters))
        (when constraints
          (fconcat (ftext " | ")
                   (fjoin (ftext " & ")
                          (mapcar (lambda (constraint) (fmt-node constraint 0))
                                  constraints))))
        (ftext ") => ")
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
                     (fmt-multiline-brace-list
                      (surface-combination-keys body)))
                    (fmt-node body 0)))))
    (surface-combination
     (fmt-brace-list (surface-combination-keys node)))
    (surface-combination-type
     (fmt-brace-list (surface-combination-type-keys node)))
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
        (if (>= (length constructors) 3)
            (fmt-multiline-brace-list constructors)
            (fmt-brace-list constructors)))))
    (surface-constructor
     (fconcat
      (when (surface-constructor-unique-p node)
        (ftext "newtype "))
      (ftext (surface-constructor-name node))
      (let ((payloads (surface-constructor-payload-types node)))
        (when payloads
          (fmt-paren-list payloads)))))
    (surface-sequence
     (fmt-bracket-list (surface-sequence-elements node)))
    (surface-branches
     (fmt-branches-chain-doc (surface-branches-branches node)))))

(defun fmt-program-item-group (item)
  (cond
    ((or (surface-import-p item)
         (surface-import-impl-p item))
     :import)
    ((or (surface-export-p item)
         (surface-export-impl-p item))
     :export)
    (t nil)))

(defun fmt-format-program (program comments)
  (setf *fmt-leading-comments* (make-hash-table :test #'eq)
        *fmt-trailing-comments* (make-hash-table :test #'eq)
        *fmt-tail-comments* nil
        *fmt-comment-presence-cache* (make-hash-table :test #'eq))
  (fmt-attach-comments program comments)
  (let* ((items (surface-program-items program))
         (doc (fempty))
         (first-p t)
         (previous nil))
    (dolist (item items)
      (let* ((signature-pair-p
               (and previous
                    (surface-signature-p previous)
                    (surface-binding-p item)
                    (string= (surface-signature-name previous)
                             (surface-binding-name item))))
             (previous-group (and previous (fmt-program-item-group previous)))
             (current-group (fmt-program-item-group item))
             (same-group-p
               (and previous-group
                    current-group
                    (eq previous-group current-group)
                    (not (and (surface-export-impl-p item)
                              (fmt-export-multiline-p previous))))))
        (unless first-p
          (setf doc (fconcat doc (fhardline)
                             (unless (or signature-pair-p same-group-p)
                               (fhardline)))))
        (setf first-p nil
              doc (fconcat doc (fmt-node item 0))
              previous item)))
    (dolist (comment *fmt-tail-comments*)
      (unless first-p
        (setf doc (fconcat doc (fhardline)))
        (setf first-p nil))
      (setf doc (fconcat doc (fmt-comment-doc comment))))
    (let ((text (render-fmt-doc (fconcat doc (fhardline))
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
