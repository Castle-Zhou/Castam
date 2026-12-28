(in-package #:castam)

;;;; Error conditions to diagnostics

(defun lexer-error->diagnostic (condition)
  (let ((line (lexer-error-line condition))
        (column (lexer-error-column condition)))
    (make-diagnostic
     :phase :lex
     :code :lex-error
     :message (lexer-error-message condition)
     :span (make-span
            :start-line line
            :start-column column
            :end-line line
            :end-column (1+ column))
     :source *diagnostic-source*
     :path *diagnostic-path*)))

(defun parser-error->diagnostic (condition)
  (let* ((token (parser-error-token condition))
         (line (token-line token))
         (column (token-column token))
         (end-column (+ column
                         (max 1 (length (token-lexeme token))))))
    (make-diagnostic
     :phase :parse
     :code :parse-error
     :message (parser-error-message condition)
     :span (make-span
            :start-line line
            :start-column column
            :end-line line
            :end-column end-column)
     :source *diagnostic-source*
     :path *diagnostic-path*)))

(defun erasure-error->diagnostic (condition)
  (make-diagnostic
   :phase :erasure
   :code (erasure-error-code condition)
   :message (erasure-error-message condition)
   :span (erasure-error-span condition)
   :term (erasure-error-term condition)
   :source *diagnostic-source*
   :path *diagnostic-path*))

(defun runtime-error->diagnostic (condition)
  (let ((details nil))
    (when (runtime-error-actor-info condition)
      (setf details (list* :actor-info (runtime-error-actor-info condition) details)))
    (when (runtime-error-stack-trace condition)
      (setf details (list* :stack-trace (runtime-error-stack-trace condition) details)))
    (make-diagnostic
     :phase :runtime
     :code (runtime-error-code condition)
     :message (runtime-error-message condition)
     :span (runtime-error-span condition)
     :term (runtime-error-term condition)
     :actual (runtime-error-value condition)
     :details details
     :source (or (runtime-error-source condition) *diagnostic-source*)
     :path (or (runtime-error-path condition) *diagnostic-path*))))

(defun condition->diagnostic (condition)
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
    (t nil)))

(defun call-capturing-diagnostic (thunk)
  (handler-case
      (funcall thunk)
    (error (condition)
      (let ((diagnostic (condition->diagnostic condition)))
        (if diagnostic
            diagnostic
            (error condition))))))

;;;; Diagnostics ordering

(defun diagnostic-sort-key (diagnostic)
  (let ((span (diagnostic-span diagnostic)))
    (list (or (diagnostic-path diagnostic) "")
          (if span (span-start-line span) most-positive-fixnum)
          (if span (span-start-column span) most-positive-fixnum)
          (if span (span-end-line span) most-positive-fixnum)
          (if span (span-end-column span) most-positive-fixnum)
          (string-downcase (symbol-name (diagnostic-phase diagnostic)))
          (string-downcase (symbol-name (diagnostic-code diagnostic)))
          (diagnostic-message diagnostic))))

(defun diagnostic-identity-key (diagnostic)
  (let ((span (diagnostic-span diagnostic)))
    (list (diagnostic-path diagnostic)
          (diagnostic-phase diagnostic)
          (diagnostic-code diagnostic)
          (diagnostic-message diagnostic)
          (if span
              (list (span-start-line span)
                    (span-start-column span)
                    (span-end-line span)
                    (span-end-column span))
              nil))))

(defun diagnostic-value-less-p (left right)
  (cond
    ((and (numberp left) (numberp right)) (< left right))
    ((and (stringp left) (stringp right)) (string< left right))
    (t (string< (format nil "~A" left) (format nil "~A" right)))))

(defun diagnostic-sort-less-p (left right)
  (let ((left-key (diagnostic-sort-key left))
        (right-key (diagnostic-sort-key right)))
    (loop for left-value in left-key
          for right-value in right-key
          when (not (equal left-value right-value))
            return (diagnostic-value-less-p left-value right-value)
          finally (return nil))))

(defun normalize-diagnostics (diagnostics)
  (let ((seen (make-hash-table :test #'equal))
        (result nil))
    (dolist (diagnostic diagnostics)
      (let ((key (diagnostic-identity-key diagnostic)))
        (unless (gethash key seen)
          (setf (gethash key seen) t)
          (push diagnostic result))))
    (stable-sort (nreverse result) #'diagnostic-sort-less-p)))

;;;; Analysis result and semantic information

(defstruct workspace-module-info
  name
  path
  source
  semantic-info
  interface)

(defstruct analysis-result
  module-name
  source
  path
  surface
  checked-program
  interface
  diagnostics
  semantic-info
  (workspace-modules nil))

(defun parse-source-recovering (source)
  (multiple-value-bind (program docs lexer-errors parser-errors)
      (parse-program-recovering-raw source)
    (declare (ignore docs))
    (values
     program
     (normalize-diagnostics
      (append (mapcar #'lexer-error->diagnostic lexer-errors)
              (mapcar #'parser-error->diagnostic parser-errors))))))

(defun analyze-source (source &key (module-name "main") path)
  (unless (stringp source)
    (let ((diagnostic
            (make-diagnostic
             :phase :parse
             :code :invalid-source
             :message "source must be a string"
             :path path)))
      (return-from analyze-source
        (make-analysis-result
         :module-name module-name
         :source source
         :path path
         :diagnostics (list diagnostic)
         :semantic-info
         (make-semantic-info :module-name module-name)))))
  (let* ((*diagnostic-source* source)
         (*diagnostic-path* path))
    (multiple-value-bind (surface parse-diagnostics)
        (parse-source-recovering source)
      (multiple-value-bind (checked interface elaboration-diagnostics
                            semantic-info)
          (elaborate-program-recovering
           surface
           :module-name module-name
           :parse-diagnostics parse-diagnostics)
        (let* ((diagnostics
                 (normalize-diagnostics
                  (append parse-diagnostics elaboration-diagnostics)))
               (holes-only-p
                 (and diagnostics
                      (every (lambda (diag)
                               (eq (diagnostic-code diag) :typed-hole))
                             diagnostics)))
               (effective-interface
                 (when (or (null diagnostics) holes-only-p)
                   interface)))
          (let ((semantic-info
                  (or semantic-info
                      (make-semantic-info :module-name module-name))))
            (make-analysis-result
             :module-name module-name
             :source source
             :path path
             :surface surface
             :checked-program (unless diagnostics checked)
             :interface effective-interface
             :diagnostics diagnostics
             :semantic-info semantic-info
             :workspace-modules
             (list (make-workspace-module-info
                    :name module-name
                    :path path
                    :source source
                    :semantic-info semantic-info
                    :interface effective-interface)))))))))

(defun analyze-prelude-source (source &key path (module-name "std"))
  (unless (stringp source)
    (let ((diagnostic
            (make-diagnostic
             :phase :parse
             :code :invalid-source
             :message "source must be a string"
             :path path)))
      (return-from analyze-prelude-source
        (make-analysis-result
         :module-name module-name
         :source source
         :path path
         :diagnostics (list diagnostic)
         :semantic-info
         (make-semantic-info :module-name module-name)))))
  (let ((*diagnostic-source* source)
        (*diagnostic-path*
          (if path
              (namestring path)
              (namestring (prelude-source-pathname)))))
    (multiple-value-bind (surface parse-diagnostics)
        (parse-source-recovering source)
      (if parse-diagnostics
          (make-analysis-result
           :module-name module-name
           :source source
           :path path
           :surface surface
           :diagnostics (normalize-diagnostics parse-diagnostics)
           :semantic-info (make-semantic-info :module-name module-name))
          (cond
            ((string= source *prelude-source*)
             (let* ((snapshot (prelude-snapshot-for-source source))
                    (semantic-info
                      (prelude-snapshot-semantic-info snapshot)))
               (make-analysis-result
                :module-name "std"
                :source source
                :path path
                :surface surface
                :diagnostics nil
                :semantic-info semantic-info)))
            ((string= source *primitive-source*)
             (let* ((snapshot (primitive-snapshot-for-source source))
                    (semantic-info
                      (primitive-snapshot-semantic-info snapshot)))
               (make-analysis-result
                :module-name "std:primitive"
                :source source
                :path path
                :surface surface
                :diagnostics nil
                :semantic-info semantic-info)))
            (t
             (handler-case
                 (multiple-value-bind (state pending diagnostics)
                     (elaborate-prelude-program
                      surface :module-name module-name :recover-p t)
                    (declare (ignore pending))
                    (let* ((semantic-info
                             (make-semantic-info
                              :module-name module-name
                              :occurrences
                              (reverse
                               (elaboration-state-semantic-occurrences
                                state))
                              :definitions
                              (reverse
                               (elaboration-state-semantic-definitions
                                state))))
                           (diagnostics
                             (normalize-diagnostics diagnostics)))
                      (make-analysis-result
                       :module-name module-name
                       :source source
                       :path path
                       :surface surface
                       :diagnostics diagnostics
                       :semantic-info semantic-info)))
                (castam-elaboration-error (condition)
                  (make-analysis-result
                   :module-name module-name
                   :source source
                   :path path
                   :surface surface
                   :diagnostics
                   (list (castam-elaboration-error-diagnostic condition))
                   :semantic-info
                   (make-semantic-info :module-name module-name))))))))))

;;;; Source store with in-memory overlay

(defstruct source-store
  (overlay (make-hash-table :test #'equal)))

(defvar *source-store* nil)

(defun source-path-key (path)
  (let* ((pathname (pathname path))
         (absolute (if (uiop:absolute-pathname-p pathname)
                       pathname
                       (merge-pathnames pathname (uiop:getcwd)))))
    (namestring (pathname absolute))))

(defun source-store-put (store path source)
  (setf (gethash (source-path-key path) (source-store-overlay store))
        source)
  store)

(defun source-store-remove (store path)
  (remhash (source-path-key path) (source-store-overlay store))
  store)

(defun source-store-overlay-read (store path)
  (when store
    (multiple-value-bind (value found-p)
        (gethash (source-path-key path) (source-store-overlay store))
      (when found-p
        (values value t)))))

(defun source-store-exists-p (store path)
  (multiple-value-bind (source found-p)
      (source-store-overlay-read store path)
    (declare (ignore source))
    (or found-p
        (not (null (probe-file path))))))

(defun source-exists-p (path)
  (source-store-exists-p *source-store* path))

;;;; LSP UTF-16 position conversion

(defun utf16-substring-width (string start end)
  (let ((limit (min end (length string)))
        (width 0))
    (loop for index from (max 0 start) below limit
          do (incf width (if (> (char-code (char string index)) #xFFFF) 2 1)))
    width))

(defun utf16-string-width (string)
  (utf16-substring-width string 0 (length string)))

(defvar *source-line-starts-cache* nil)

(defun compute-source-line-starts (source)
  (let* ((length (length source))
         (starts (make-array 64 :adjustable t :fill-pointer 0))
         (index 0))
    (vector-push-extend 0 starts)
    (loop while (< index length)
          for character = (char source index)
          do (cond
               ((char= character #\NewLine)
                (let ((next (1+ index)))
                  (when (< next length)
                    (vector-push-extend next starts))
                  (setf index next)))
               ((char= character #\Return)
                (let ((next (if (and (< (1+ index) length)
                                     (char= (char source (1+ index))
                                            #\NewLine))
                                (+ index 2)
                                (1+ index))))
                  (when (< next length)
                    (vector-push-extend next starts))
                  (setf index next)))
               (t
                (incf index))))
    (make-array (length starts) :initial-contents starts)))

(defun source-line-starts (source)
  (let ((hit (find-if (lambda (entry)
                        (and (eq (first entry) source)
                             (= (second entry) (length source))))
                      *source-line-starts-cache*)))
    (if hit
        (third hit)
        (let ((starts (compute-source-line-starts source)))
          (setf *source-line-starts-cache*
                (cons (list source (length source) starts)
                      (subseq *source-line-starts-cache*
                              0 (min 3 (length *source-line-starts-cache*)))))
          starts))))

(defun source-line-start-index (source target-line)
  (when (and (integerp target-line) (>= target-line 1))
    (let ((starts (source-line-starts source)))
      (when (<= target-line (length starts))
        (aref starts (1- target-line))))))

(defun source-line-end-index (source line-start)
  (let ((length (length source))
        (index line-start))
    (loop while (< index length)
          for character = (char source index)
          until (or (char= character #\NewLine)
                    (char= character #\Return))
          do (incf index))
    index))

(defun source-position->lsp (source line column)
  (let* ((line-start (source-line-start-index source line))
         (line-end
           (if line-start
               (source-line-end-index source line-start)
               (length source)))
         (character-offset
           (if line-start
               (max 0 (min (1- (or column 1))
                           (- line-end line-start)))
               0)))
    (values (1- (max 1 line))
            (if line-start
                (utf16-substring-width source line-start
                                       (+ line-start character-offset))
                0))))

(defun span->lsp-range (source span)
  (when span
    (multiple-value-bind (start-line start-character)
        (source-position->lsp source
                              (span-start-line span)
                              (span-start-column span))
      (multiple-value-bind (end-line end-character)
          (source-position->lsp source
                                (span-end-line span)
                                (span-end-column span))
        (values start-line start-character end-line end-character)))))
