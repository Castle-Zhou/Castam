(in-package #:castam)

(defun source-line-text (source line)
  (when (and (stringp source) (integerp line) (plusp line))
    (let ((start 0)
          (current 1)
          (length (length source)))
      (loop
        (let ((end start)
              (next nil))
          (loop while (< end length)
                for character = (char source end)
                do (cond
                     ((char= character #\NewLine)
                      (setf next (1+ end))
                      (return))
                     ((char= character #\Return)
                      (setf next
                            (if (and (< (1+ end) length)
                                     (char= (char source (1+ end))
                                            #\NewLine))
                                (+ end 2)
                                (1+ end)))
                      (return))
                     (t (incf end))))
          (when (= current line)
            (return-from source-line-text (subseq source start end)))
          (when (or (null next) (>= next length))
            (return-from source-line-text nil))
          (setf start next)
          (incf current))))))

(defun diagnostic-caret-prefix (line-text column)
  (let ((width (max 0 (1- (or column 1)))))
    (with-output-to-string (stream)
      (dotimes (index width)
        (if (and line-text
                 (< index (length line-text))
                 (char= (char line-text index) #\Tab))
            (write-char #\Tab stream)
            (write-char #\Space stream))))))

(defun diagnostic-header-string (diagnostic)
  (let ((span (diagnostic-span diagnostic))
        (path (diagnostic-path diagnostic)))
    (if span
        (format nil "~@[~A: ~]~(~A~)/~(~A~) at ~D:~D: ~A"
                path
                (diagnostic-phase diagnostic)
                (diagnostic-code diagnostic)
                (span-start-line span)
                (span-start-column span)
                (diagnostic-message diagnostic))
        (format nil "~@[~A: ~]~(~A~)/~(~A~): ~A"
                path
                (diagnostic-phase diagnostic)
                (diagnostic-code diagnostic)
                (diagnostic-message diagnostic)))))

(declaim (ftype (function (t) t) repl-core-term-doc)
         (ftype (function (t) integer) repl-meta-display-label)
         (ftype (function (t integer) string) render-fmt-doc)
         (special *repl-binder-scope*)
         (special *meta-display-table*)
         (special *meta-display-counter*))

(defun diagnostic-readback-term (value)
  (loop for depth from 0 below 64
        do (let ((term (handler-case (readback-value value depth)
                         (error () nil))))
             (when term (return term)))))

(defun diagnostic-value-string (value)
  (unless (null value)
    (typecase value
      (integer (format nil "~D" value))
      (keyword (string-downcase (symbol-name value)))
      (string value)
      (character (format nil "~S" value))
      (t
       (let ((term (diagnostic-readback-term value)))
         (cond
           (term
            (render-fmt-doc (repl-core-term-doc term) 100000))
           (t
            (handler-case (oracle-format-value value)
              (error ()
                (let ((*print-level* 4)
                      (*print-length* 16))
                  (format nil "~S" value)))))))))))

(defun call-with-diagnostic-display-context (function)
  (let ((*meta-display-table* (make-hash-table :test #'eq))
        (*meta-display-counter* 0))
    (funcall function)))

(defun diagnostic-meta-cells-of-term (term)
  (when term (core-term-meta-cells term)))

(defun diagnostic-meta-cells-of-value (value)
  (when value
    (let ((term (diagnostic-readback-term value)))
      (when term (core-term-meta-cells term)))))

(defun write-diagnostic-meta-types (stream cells)
  (dolist (cell cells)
    (when *meta-display-table*
      (repl-meta-display-label cell)))
  (let ((pending
          (stable-sort (remove-duplicates cells :key #'meta-cell-id :test #'eql)
                       (lambda (left right)
                         (< (or (gethash left *meta-display-table*) 0)
                            (or (gethash right *meta-display-table*) 0)))))
        (seen (make-hash-table :test #'eql)))
    (when pending
      (format stream "  metas:~%")
      (loop while pending
            do (let ((cell (pop pending)))
                 (unless (gethash (meta-cell-id cell) seen)
                   (setf (gethash (meta-cell-id cell) seen) t)
                   (let* ((id (repl-meta-display-label cell))
                          (context (meta-cell-context cell))
                          (type-term
                            (handler-case
                                (readback-value
                                 (meta-cell-type-semantic cell)
                                 (or (meta-cell-depth cell) 0))
                              (error () (meta-cell-type-core cell))))
                          (*repl-binder-scope*
                            (mapcar #'kernel-binding-name
                                    (kernel-context-bindings context)))
                          (type-text
                            (if type-term
                                (render-fmt-doc
                                 (repl-core-term-doc type-term) 100000)
                                "?")))
                     (format stream "    ?~D: ~A~%" id type-text)
                     (dolist (new-cell (diagnostic-meta-cells-of-term type-term))
                       (unless (or (gethash (meta-cell-id new-cell) seen)
                                   (member new-cell pending
                                           :key #'meta-cell-id :test #'eql))
                         (setf pending
                               (append pending (list new-cell))))))))))))

(defparameter *runtime-stack-trace-max-frames* 32)
(defparameter *runtime-stack-trace-head-frames* 24)
(defparameter *runtime-stack-trace-tail-frames* 8)

(defun runtime-stack-frame-equal-p (left right)
  (and (null (runtime-stack-frame-elided-tail-count left))
       (null (runtime-stack-frame-elided-tail-count right))
       (equal (runtime-stack-frame-name left)
              (runtime-stack-frame-name right))
       (equal (runtime-stack-frame-path left)
              (runtime-stack-frame-path right))
       (eq (not (null (runtime-stack-frame-tail-p left)))
           (not (null (runtime-stack-frame-tail-p right))))
       (let ((ls (runtime-stack-frame-span left))
             (rs (runtime-stack-frame-span right)))
         (if (and ls rs)
             (and (eql (span-start-line ls) (span-start-line rs))
                  (eql (span-start-column ls) (span-start-column rs)))
             (and (null ls) (null rs))))))

(defun fold-runtime-stack-frames (frames)
  (let ((result nil)
        (cursor frames))
    (loop while cursor
          do (let ((head (first cursor)))
               (if (runtime-stack-frame-elided-tail-count head)
                   (progn
                     (push (list :elided-tail
                                 (runtime-stack-frame-elided-tail-count head))
                           result)
                     (setf cursor (rest cursor)))
                   (let ((count 1)
                         (next (rest cursor)))
                     (loop while (and next
                                      (runtime-stack-frame-equal-p head (first next)))
                           do (incf count)
                              (setf next (rest next)))
                     (cond
                       ((>= count 3)
                        (push (list :frame head) result)
                        (push (list :repeated (1- count)) result))
                       (t
                        (loop repeat count
                              do (push (list :frame head) result))))
                     (setf cursor next)))))
    (nreverse result)))

(defun truncate-runtime-stack-entries (entries)
  (let ((total (length entries)))
    (if (<= total *runtime-stack-trace-max-frames*)
        entries
        (let* ((head-n (min *runtime-stack-trace-head-frames* total))
               (tail-n (min *runtime-stack-trace-tail-frames*
                            (max 0 (- total head-n))))
               (omitted (- total head-n tail-n)))
          (append (subseq entries 0 head-n)
                  (list (list :omitted omitted))
                  (subseq entries (- total tail-n)))))))

(defun write-runtime-stack-trace (details stream)
  (let ((actor-info (getf details :actor-info))
        (frames (getf details :stack-trace)))
    (when actor-info
      (let* ((actor-id (getf actor-info :id))
             (spawn-span (getf actor-info :spawn-span))
             (spawn-path (getf actor-info :spawn-path)))
        (cond
          ((and spawn-path spawn-span)
           (format stream "  in actor #~D (spawned at ~A:~D:~D)~%"
                   actor-id spawn-path
                   (span-start-line spawn-span)
                   (span-start-column spawn-span)))
          (spawn-span
           (format stream "  in actor #~D (spawned at ~D:~D)~%"
                   actor-id
                   (span-start-line spawn-span)
                   (span-start-column spawn-span)))
          (t
           (format stream "  in actor #~D~%" actor-id)))))
    (when frames
      (let ((entries (truncate-runtime-stack-entries
                      (fold-runtime-stack-frames frames))))
        (format stream "  stack trace:~%")
        (dolist (entry entries)
          (ecase (first entry)
            (:frame
             (let* ((frame (second entry))
                    (name (or (runtime-stack-frame-name frame) "<unknown>"))
                    (path (runtime-stack-frame-path frame))
                    (span (runtime-stack-frame-span frame))
                    (tail-suffix (if (runtime-stack-frame-tail-p frame)
                                     " [tail call]"
                                     "")))
               (cond
                 ((and path span)
                  (format stream "    at ~A (~A:~D:~D)~A~%"
                          name path
                          (span-start-line span)
                          (span-start-column span)
                          tail-suffix))
                 (span
                  (format stream "    at ~A (~D:~D)~A~%"
                          name
                          (span-start-line span)
                          (span-start-column span)
                          tail-suffix))
                 (path
                  (format stream "    at ~A (~A)~A~%"
                          name path tail-suffix))
                 (t
                  (format stream "    at ~A~A~%" name tail-suffix)))))
            (:repeated
             (let ((count (second entry)))
               (format stream "    ... repeated ~D time~P ...~%" count count)))
            (:elided-tail
             (let ((count (second entry)))
               (format stream "    ... (~D earlier tail call~P elided)~%"
                       count count)))
            (:omitted
             (let ((count (second entry)))
               (format stream "    ... (~D frame~P omitted) ...~%"
                       count count)))))))))

(defun write-diagnostic-details (diagnostic stream)
  (let* ((details (diagnostic-details diagnostic))
         (context (and (eq (diagnostic-code diagnostic) :typed-hole)
                       (getf details :context)))
         (*repl-binder-scope*
           (mapcar (lambda (entry) (getf entry :name)) context))
         (target-core (and (eq (diagnostic-code diagnostic) :typed-hole)
                           (getf details :target-type)))
         (expected
           (if target-core
               (render-fmt-doc (repl-core-term-doc target-core) 100000)
               (diagnostic-value-string (diagnostic-expected diagnostic))))
         (actual (diagnostic-value-string (diagnostic-actual diagnostic)))
         (referenced-cells nil))
    (flet ((record-term (term)
             (dolist (cell (diagnostic-meta-cells-of-term term))
               (pushnew cell referenced-cells :test #'eq))))
      (if target-core
          (record-term target-core)
          (dolist (cell (diagnostic-meta-cells-of-value
                         (diagnostic-expected diagnostic)))
            (pushnew cell referenced-cells :test #'eq)))
      (dolist (cell (diagnostic-meta-cells-of-value
                     (diagnostic-actual diagnostic)))
        (pushnew cell referenced-cells :test #'eq))
      (cond
        ((and expected actual)
         (format stream "  expected: ~A~%  actual:   ~A~%" expected actual))
        (expected
         (format stream "  expected: ~A~%" expected))
        (actual
         (format stream "  actual:   ~A~%" actual)))
      (when context
        (format stream "  context:~%")
        (dolist (entry context)
          (let ((name (getf entry :name))
                (type-term (getf entry :type)))
            (record-term type-term)
            (format stream "    ~A: ~A~%"
                    (or name "_")
                    (if type-term
                        (render-fmt-doc (repl-core-term-doc type-term) 100000)
                        "?")))))
      (let ((constraints (getf details :constraints)))
        (when constraints
          (format stream "  constraints:~%")
          (dolist (constraint constraints)
            (let* ((interface (getf constraint :interface))
                   (arguments (getf constraint :arguments))
                   (rendered
                     (mapcar (lambda (argument)
                               (record-term argument)
                               (render-fmt-doc
                                (repl-core-term-doc argument) 100000))
                             arguments)))
              (format stream "    ~A~A~%"
                      interface
                      (if arguments
                          (format nil "(~{~A~^, ~})" rendered)
                          ""))))))
      (write-runtime-stack-trace details stream)
      (write-diagnostic-meta-types stream referenced-cells))))

(defun write-diagnostic-report (diagnostic stream)
  (write-line (diagnostic-header-string diagnostic) stream)
  (let ((span (diagnostic-span diagnostic))
        (source (diagnostic-source diagnostic)))
    (when (and span source)
      (let ((line-text (source-line-text source (span-start-line span))))
        (when line-text
          (format stream " |~C~A~%" #\Tab line-text)
          (format stream " |~C~A^~%" #\Tab
                  (diagnostic-caret-prefix
                   line-text (span-start-column span)))))))
  (if *meta-display-table*
      (write-diagnostic-details diagnostic stream)
      (let ((*meta-display-table* (make-hash-table :test #'eq))
            (*meta-display-counter* 0))
        (write-diagnostic-details diagnostic stream)))
  (finish-output stream))

(defun check-program (program &key (module-name "main"))
  (handler-case
      (elaborate-program program :module-name module-name)
    (lexer-error (condition)
      (lexer-error->diagnostic condition))
    (parser-error (condition)
      (parser-error->diagnostic condition))
    (castam-elaboration-error (condition)
      (castam-elaboration-error-diagnostic condition))
    (core-type-error (condition)
      (core-type-error->diagnostic condition))
    (core-definition-error (condition)
      (core-definition-error->diagnostic condition))
    (core-eval-error (condition)
      (core-eval-error->diagnostic condition))
    (core-syntax-error (condition)
      (core-syntax-error->diagnostic condition))))

(defun check-source (source &key (module-name "main"))
  (let ((result (analyze-source source :module-name module-name)))
    (if (analysis-result-diagnostics result)
        (first (analysis-result-diagnostics result))
        (analysis-result-checked-program result))))

(defun osworld-reference-type (state)
  (make-core-app-group
   :function
   (make-core-app-group
    :function (make-core-global :id "std:World")
    :arguments (list (make-core-global :id "std:OSState")))
   :arguments
   (list (make-core-constructor
          :owner (make-core-global :id "std:OSState")
          :name state
          :unique-id (format nil "std:OSState:ctor:~A" state)
          :arguments nil))))

(defun entry-type-kind (declared-type global-env)
  (let* ((pi-term (sem-pi-group-term declared-type))
         (binders (core-pi-group-binders pi-term)))
    (cond
      ((null binders) :zero)
      ((= 1 (length binders))
       (let* ((binder (first binders))
              (domain (instantiate-pi-domain declared-type nil))
              (result (instantiate-pi-result
                       declared-type (list (make-sem-neutral-var 0))))
              (ready-reference
                (eval-core (osworld-reference-type "Ready") nil global-env))
              (done-reference
                (eval-core (osworld-reference-type "Done") nil global-env)))
         (when (and (eq (core-effective-binder-multiplicity binder)
                        :affine)
                    (eq (core-effective-pi-result-multiplicity pi-term)
                        :affine)
                    (multiple-value-bind (ok reason)
                        (convert-type domain ready-reference)
                      (declare (ignore reason))
                      ok)
                    (multiple-value-bind (ok reason)
                        (convert-type result done-reference)
                      (declare (ignore reason))
                      ok))
           :osworld)))
      (t nil))))

(defun export-record-field-slot (record-type index)
  (multiple-value-bind (slot field-type)
      (record-type-runtime-field-info record-type index)
    (declare (ignore field-type))
    slot))

(defun resolve-entry-target (checked-program module-name entry)
  (let* ((global-env (checked-program-global-env checked-program))
         (export-id (format nil "~A:$export" module-name))
         (export-definition
           (lookup-core-definition global-env export-id))
         (export-type
           (when export-definition
             (eval-core (core-definition-signature export-definition)
                        nil global-env))))
    (cond
      ((null entry)
       (if export-definition
           (values export-type
                   (make-erased-global :id export-id)
                   nil)
           (values nil nil
                   (make-diagnostic
                    :phase :driver
                    :code :entry-not-found
                    :message
                    (format nil "module ~S has no export entry" module-name)
                    :details (list :entry export-id)))))
      ((and export-definition (sem-record-type-p export-type))
       (let* ((fields (core-record-type-fields
                       (sem-record-type-term export-type)))
              (index (position entry fields
                               :key #'core-field-name
                               :test #'string=)))
         (if index
             (let ((prior-values
                     (loop for field-index from 0 below index
                           collect (make-sem-neutral-var
                                    (+ 100000000 field-index)))))
               (values
                (instantiate-record-field-type
                 export-type index prior-values)
                (make-erased-projection
                 :object (make-erased-global :id export-id)
                 :slot (export-record-field-slot export-type index)
                 :key entry)
                nil))
             (values
              nil nil
              (make-diagnostic
               :phase :driver
               :code :entry-not-found
               :message
               (format nil "entry ~S is not present in the module export"
                       entry)
               :details (list :entry entry :module module-name))))))
      (t
       (let* ((entry-id (format nil "~A:~A" module-name entry))
              (definition (lookup-core-definition global-env entry-id)))
         (if (null definition)
             (values nil nil
                     (make-diagnostic
                      :phase :driver
                      :code :entry-not-found
                      :message (format nil "entry definition ~S was not found"
                                       entry-id)
                      :details (list :entry entry-id)))
             (values
              (eval-core (core-definition-signature definition)
                         nil global-env)
              (make-erased-global :id entry-id)
              nil)))))))

(defun run-checked-program
    (checked-program module-name entry &key (args nil) definition-cache)
  (multiple-value-bind (declared-type function-term diagnostic)
      (resolve-entry-target checked-program module-name entry)
    (when diagnostic
      (return-from run-checked-program diagnostic))
    (let* ((global-env (checked-program-global-env checked-program))
           (entry-id (if (stringp entry)
                         (format nil "~A:~A" module-name entry)
                         (format nil "~A:$export" module-name))))
      (unless (and declared-type (sem-pi-group-p declared-type))
        (return-from run-checked-program
          (make-diagnostic
           :phase :driver
           :code :entry-not-function
           :message (format nil "entry ~S does not have a function type"
                            entry-id)
           :details (list :entry entry-id))))
      (let ((kind (entry-type-kind declared-type global-env)))
        (unless kind
          (return-from run-checked-program
            (make-diagnostic
             :phase :driver
             :code :entry-not-zero-arity
             :message
             (format nil
                     "entry ~S must be a zero-parameter function or an affine OSWorld entry"
                     entry-id)
             :details (list :entry entry-id))))
        (handler-case
            (let* ((erased-program
                     (erase-program checked-program
                                    :definition-cache definition-cache))
                   (entry-arguments
                     (if (eq kind :osworld)
                         (list
                          (make-erased-runtime-value
                           :value
                           (runtime-make-osworld-handle
                            :ready :token "os-world-0")))
                         nil))
                   (value
                     (let* ((session (make-runtime-session
                                      :program-arguments args))
                            (context (new-runtime-context
                                      erased-program :session session))
                            (exec (make-runtime-exec
                                   :context context :scheduler nil
                                   :current-task nil)))
                       (eval-erased-term
                        (make-erased-app
                         :function function-term
                         :arguments entry-arguments)
                        erased-program nil exec))))
              (when (eq kind :osworld)
                (unless (and (rt-handle-p value)
                             (eq (rt-handle-state value) :done))
                  (signal-runtime-error
                   :osworld-not-done
                   "OSWorld entry must return an OSWorld(Done) token"
                   :value value)))
              value)
          (erasure-error (condition)
            (erasure-error->diagnostic condition))
          (runtime-error (condition)
            (runtime-error->diagnostic condition)))))))

(defun run-source (source
                   &key
                     (module-name "main")
                     (entry "main")
                     (args nil))
  (let ((*diagnostic-source* source))
    (let ((checked (check-source source :module-name module-name)))
      (if (diagnostic-p checked)
          checked
          (run-checked-program checked module-name entry :args args)))))
