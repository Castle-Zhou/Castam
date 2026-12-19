(in-package #:castam)

(defstruct module-source
  name
  path
  surface
  dependencies
  (declarations nil)
  (ffi-manifest nil))

(defun root-directory-string (root)
  (let ((string (etypecase root
                  (pathname (namestring root))
                  (string root))))
    (when (zerop (length string))
      (module-fail :invalid-module-root "module search root is empty"))
    (if (char= (char string (1- (length string))) #\/)
        string
        (concatenate 'string string "/"))))

(defun module-file-path (root module-path suffix)
  (pathname (concatenate 'string
                         (root-directory-string root)
                         module-path
                         suffix)))

(defun split-module-path (module-path)
  (let ((segments nil)
        (start 0))
    (loop for index from 0 below (length module-path)
          when (char= (char module-path index) #\/)
            do (push (subseq module-path start index) segments)
               (setf start (1+ index)))
    (push (subseq module-path start) segments)
    (nreverse segments)))

(defun validate-module-path (module-path node)
  (unless (and (stringp module-path) (plusp (length module-path)))
    (module-fail :invalid-module-path
                 "module path must be a non-empty string"
                 :span (surface-span node)
                 :details (list :path module-path)))
  (when (char= (char module-path 0) #\/)
    (module-fail :invalid-module-path
                 "module path must be relative"
                 :span (surface-span node)
                 :details (list :path module-path)))
  (when (find #\\ module-path)
    (module-fail :invalid-module-path
                 "module path must use '/' separators"
                 :span (surface-span node)
                 :details (list :path module-path)))
  (let ((segments (split-module-path module-path)))
    (dolist (segment segments)
      (when (or (zerop (length segment))
                (string= segment ".")
                (string= segment ".."))
        (module-fail :invalid-module-path
                     (format nil "invalid module path segment ~S" segment)
                     :span (surface-span node)
                     :details (list :path module-path))))
    (let ((last (car (last segments))))
      (when (or (and (>= (length last) 2)
                     (string= ".d" last :start2 (- (length last) 2)))
                (and (>= (length last) 4)
                     (string= ".ffi" last :start2 (- (length last) 4))))
        (module-fail :reserved-module-name
                     (format nil "module name ~S uses a reserved suffix" last)
                     :span (surface-span node)
                     :details (list :path module-path))))))

(defun read-source-file (path)
  (with-output-to-string (output)
    (with-open-file (input path
                           :direction :input
                           :external-format :utf-8
                           :if-does-not-exist :error)
      (loop for line = (read-line input nil nil)
            while line
            do (write-string line output)
               (terpri output)))))

(defun resolve-module-source-path (search-roots module-path node)
  (validate-module-path module-path node)
  (let ((implementation nil)
        (declaration nil)
        (binding nil))
    (dolist (root search-roots)
      (let ((ctm (module-file-path root module-path ".ctm"))
            (dctm (module-file-path root module-path ".d.ctm"))
            (ffi (module-file-path root module-path ".ffi.ctm")))
        (when (and (null implementation) (probe-file ctm))
          (setf implementation ctm
                declaration dctm
                binding ffi))))
    (when implementation
      (let ((existing-declaration
              (and declaration (probe-file declaration)))
            (existing-binding
              (and binding (probe-file binding))))
        (when (and existing-binding (not existing-declaration))
          (module-fail :missing-module-declaration
                       "FFI binding has no declaration overlay"
                       :span (surface-span node)
                       :details (list :path module-path
                                      :file (namestring existing-binding))))
        (return-from resolve-module-source-path
          (values implementation existing-declaration existing-binding))))
    (dolist (root search-roots)
      (let ((dctm (module-file-path root module-path ".d.ctm"))
            (ffi (module-file-path root module-path ".ffi.ctm")))
        (when (probe-file dctm)
          (module-fail :missing-module-implementation
                       "declaration overlay has no module implementation"
                       :span (surface-span node)
                       :details (list :path module-path
                                      :file (namestring dctm))))
        (when (probe-file ffi)
          (module-fail :missing-module-implementation
                       "FFI binding has no module implementation"
                       :span (surface-span node)
                       :details (list :path module-path
                                      :file (namestring ffi))))))
    (module-fail :module-not-found
                 (format nil "module ~S was not found" module-path)
                 :span (surface-span node)
                 :details (list :path module-path))
    nil))

(defun collect-import-paths-from-sexpr (sexpr)
  (let ((paths nil))
    (labels ((walk (node)
               (cond
                 ((and (consp node)
                       (member (first node) '(:import :import-impl) :test #'eq)
                       (stringp (second node)))
                  (pushnew (second node) paths :test #'string=))
                 ((consp node)
                  (dolist (child node) (walk child))))))
      (walk sexpr))
    (nreverse paths)))

(defun surface-module-dependencies (surface)
  (collect-import-paths-from-sexpr
   (surface-ast->s-expression surface)))

(defun visit-module-source (search-roots module-path table order stack)
  (let ((status (gethash module-path table)))
    (cond
      ((eq status :loading)
       (let ((cycle (reverse (cons module-path stack))))
         (module-fail :module-cycle
                      (format nil "module dependency cycle: ~{~A~^ -> ~}"
                              cycle)
                      :details (list :cycle cycle))))
      ((eq status :done)
       order)
      (t
       (let* ((node (make-surface-import :path module-path :span nil)))
         (multiple-value-bind (path declaration binding)
             (resolve-module-source-path search-roots module-path node)
           (let* ((source (read-source-file path))
                  (surface (parse-program-raw source))
                  (dependencies (surface-module-dependencies surface))
                  (declarations
                    (when declaration
                      (parse-declaration-overlay-source
                       (read-source-file declaration))))
                  (ffi-manifest
                    (cond
                      ((and declarations (not binding))
                       (module-fail :missing-ffi-binding
                                    "declaration overlay has no FFI binding manifest"
                                    :details (list :path module-path)))
                      (binding
                       (let* ((binding-source (read-source-file binding))
                              (manifest
                                (parse-ffi-manifest-source binding-source)))
                         (validate-ffi-manifest
                          manifest declarations (namestring binding))))
                      (t nil))))
             (setf (gethash module-path table) :loading)
             (dolist (dependency dependencies)
               (setf order
                     (visit-module-source search-roots dependency table order
                                          (cons module-path stack))))
             (setf (gethash module-path table) :done)
             (nconc order
                    (list (make-module-source
                           :name module-path
                           :path path
                           :surface surface
                           :dependencies dependencies
                           :declarations declarations
                           :ffi-manifest ffi-manifest))))))))))

(defun check-project-internal (root module-name search-roots)
  (let* ((roots (or search-roots (list root)))
         (table (make-hash-table :test #'equal))
         (order (visit-module-source roots module-name table nil nil))
         (prior-definitions nil)
         (interfaces (make-hash-table :test #'equal))
         (oracle-bindings nil)
         (final-checked nil))
    (dolist (source order)
      (let ((imports
              (mapcar (lambda (dependency)
                        (cons dependency
                              (gethash dependency interfaces)))
                      (surface-module-dependencies
                       (module-source-surface source)))))
        (multiple-value-bind (checked interface)
            (elaborate-program
             (module-source-surface source)
             :module-name (module-source-name source)
             :module-imports imports
             :prior-definitions prior-definitions
             :declarations (module-source-declarations source)
             :ffi-manifest (module-source-ffi-manifest source))
          (when (diagnostic-p checked)
            (return-from check-project-internal checked))
          (setf final-checked checked
                (gethash (module-source-name source) interfaces) interface
                prior-definitions
                (remove-if (lambda (definition)
                             (module-prefix-p (core-definition-id definition)
                                              "std"))
                           (checked-program-runtime-definitions checked))
                oracle-bindings
                (append oracle-bindings
                        (module-oracle-bindings
                         (module-source-name source)
                         (module-source-declarations source)
                         (module-source-ffi-manifest source)))))))
    (when final-checked
      (setf (checked-program-oracles final-checked) oracle-bindings))
    final-checked))

(defun check-project (root &key (module "main") search-roots)
  (handler-case
      (check-project-internal root module search-roots)
    (castam-elaboration-error (condition)
      (castam-elaboration-error-diagnostic condition))
    (lexer-error (condition)
      (lexer-error->diagnostic condition))
    (parser-error (condition)
      (parser-error->diagnostic condition))
    (core-type-error (condition)
      (core-type-error->diagnostic condition))
    (core-definition-error (condition)
      (core-definition-error->diagnostic condition))
    (core-eval-error (condition)
      (core-eval-error->diagnostic condition))
    (core-syntax-error (condition)
      (core-syntax-error->diagnostic condition))))

(defun run-project
    (root &key (module "main") (entry "main") search-roots (args nil))
  (let ((checked (check-project root :module module
                                     :search-roots search-roots)))
    (if (diagnostic-p checked)
        checked
        (run-checked-program checked module entry :args args))))
