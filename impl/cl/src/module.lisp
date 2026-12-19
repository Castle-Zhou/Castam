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

(defun builtin-std-library-root ()
  (handler-case
      (asdf:system-relative-pathname "castam" "std/")
    (error ()
      (merge-pathnames "std/" (or *compile-file-pathname* #p"./")))))

(defun std-module-path-p (module-path)
  (or (string= module-path "std")
      (and (>= (length module-path) 4)
           (string= "std/" module-path :end2 4))))

(defun resolve-module-source-path (search-roots module-path node)
  (validate-module-path module-path node)
  (when (std-module-path-p module-path)
    (let ((root (builtin-std-library-root)))
      (when (string= module-path "std")
        (module-fail :module-not-found
                     "standard library root is not a module"
                     :span (surface-span node)
                     :details (list :path module-path)))
      (let ((ctm (module-file-path
                  root (subseq module-path 4) ".ctm")))
        (when (probe-file ctm)
          (return-from resolve-module-source-path (values ctm nil nil))))
      (module-fail :module-not-found
                   (format nil "standard library module ~S was not found"
                           module-path)
                   :span (surface-span node)
                   :details (list :path module-path))))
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

(defun global-library-roots ()
  (let ((configured (uiop:getenv "CASTAM_LIB")))
    (if (and configured (plusp (length configured)))
        (mapcar (lambda (entry)
                  (root-directory-string
                   (uiop:ensure-directory-pathname entry)))
                (uiop:split-string configured :separator ":"))
        (list (root-directory-string
               (uiop:ensure-directory-pathname
                (merge-pathnames ".castam/lib/" (user-homedir-pathname))))))))

(defstruct project-config
  manifest-path
  directory
  name
  root
  lib-roots
  main-module
  entry
  manifest-p
  search-roots)

(defun project-directory-name (directory)
  (let* ((trimmed (string-right-trim "/" (root-directory-string directory)))
         (position (position #\/ trimmed :from-end t)))
    (let ((name (if position (subseq trimmed (1+ position)) trimmed)))
      (if (plusp (length name)) name "project"))))

(defun manifest-relative-segments (path field node)
  (declare (ignore node))
  (when (or (not (stringp path))
            (zerop (length path))
            (char= (char path 0) #\/)
            (find #\\ path))
    (module-fail :invalid-project-manifest
                 (format nil "project manifest field ~S must be a relative path"
                         field)
                 :details (list :field field :value path)))
  (let ((segments nil))
    (dolist (segment (split-module-path path) (nreverse segments))
      (cond
        ((zerop (length segment))
         (module-fail :invalid-project-manifest
                      (format nil "project manifest field ~S has an empty path segment"
                              field)
                      :details (list :field field :value path)))
        ((string= segment ".")
         nil)
        ((string= segment "..")
         (module-fail :invalid-project-manifest
                      (format nil "project manifest field ~S cannot escape the project root"
                              field)
                      :details (list :field field :value path)))
        (t (push segment segments))))))

(defun resolve-manifest-directory (base path field node)
  (let ((segments (manifest-relative-segments path field node)))
    (if (null segments)
        (root-directory-string base)
        (concatenate 'string
                     (root-directory-string base)
                     (format nil "~{~A~^/~}/" segments)))))

(defun manifest-module-path (path field node)
  (let* ((segments (manifest-relative-segments path field node))
         (last (car (last segments)))
         (last-length (and last (length last))))
    (when (null segments)
      (module-fail :invalid-project-manifest
                   (format nil "project manifest field ~S must name a .ctm file"
                           field)
                   :details (list :field field :value path)))
    (when (or (and (>= last-length 6)
                   (string= ".d.ctm" last
                            :start2 (- last-length 6)))
              (and (>= last-length 8)
                   (string= ".ffi.ctm" last
                            :start2 (- last-length 8))))
      (module-fail :invalid-project-manifest
                   (format nil "project manifest field ~S cannot name a declaration or FFI file"
                           field)
                   :details (list :field field :value path)))
    (let ((stripped
            (if (and (>= last-length 4)
                     (string= ".ctm" last
                              :start2 (- last-length 4)))
                (subseq last 0 (- last-length 4))
                last)))
      (when (zerop (length stripped))
        (module-fail :invalid-project-manifest
                     (format nil "project manifest field ~S has an empty module name"
                             field)
                     :details (list :field field :value path)))
      (format nil "~{~A~^/~}"
              (append (butlast segments) (list stripped))))))

(defun runtime-string-list-value (value field)
  (labels ((walk (current collected)
             (unless (rt-constructor-p current)
               (module-fail :invalid-project-manifest
                            (format nil "project manifest field ~S must be a List(String)"
                                    field)))
             (cond
               ((string= (rt-constructor-name current) "Nil")
                (nreverse collected))
               ((string= (rt-constructor-name current) "Cons")
                (let ((slots (rt-constructor-slots current)))
                  (unless (= 2 (length slots))
                    (module-fail :invalid-project-manifest
                                 (format nil "project manifest field ~S has a malformed list"
                                         field)))
                  (unless (rt-string-p (first slots))
                    (module-fail :invalid-project-manifest
                                 (format nil "project manifest field ~S must contain strings"
                                         field)))
                  (walk (second slots)
                        (cons (rt-string-value (first slots)) collected))))
               (t
                (module-fail :invalid-project-manifest
                             (format nil "project manifest field ~S must be a List(String)"
                                     field))))))
    (walk value nil)))

(defun manifest-string-field (value field)
  (unless (rt-string-p value)
    (module-fail :invalid-project-manifest
                 (format nil "project manifest field ~S must be a String" field)))
  (rt-string-value value))

(defun evaluate-project-manifest (manifest-file directory)
  (let* ((directory-string (root-directory-string directory))
         (roots (cons directory-string (global-library-roots)))
         (checked (check-project-internal directory-string "project" roots)))
    (when (diagnostic-p checked)
      (return-from evaluate-project-manifest checked))
    (let* ((export-definition
             (find "project:$export"
                   (checked-program-definitions checked)
                   :key #'core-definition-id :test #'string=)))
      (unless export-definition
        (module-fail :invalid-project-manifest
                     "project manifest must export a configuration record"))
      (let ((signature (core-definition-signature export-definition)))
        (unless (core-record-type-p signature)
          (module-fail :invalid-project-manifest
                       "project manifest export must be a configuration record"))
        (let* ((erased (erase-program checked))
               (erased-definition
                 (find "project:$export"
                       (erased-program-definitions erased)
                       :key #'erased-definition-id :test #'string=)))
          (unless erased-definition
            (module-fail :invalid-project-manifest
                         "project manifest export has no runtime value"))
          (let* ((raw (eval-erased-term
                       (erased-definition-body erased-definition) erased))
                 (fields (core-record-type-fields signature))
                 (slots (if (rt-record-p raw) (rt-record-slots raw) nil)))
            (unless (and (rt-record-p raw)
                         (= (length fields) (length slots)))
              (module-fail :invalid-project-manifest
                           "project manifest export must evaluate to a record"))
            (let ((name nil)
                  (name-p nil)
                  (root-value nil)
                  (root-p nil)
                  (lib nil)
                  (lib-p nil)
                  (main nil)
                  (main-p nil)
                  (entry nil)
                  (entry-p nil))
              (loop for field in fields
                    for slot in slots
                    do (let ((field-name (core-field-name field)))
                         (cond
                           ((string= field-name "name")
                            (setf name (manifest-string-field slot field-name)
                                  name-p t))
                           ((string= field-name "root")
                            (setf root-value (manifest-string-field slot field-name)
                                  root-p t))
                           ((string= field-name "lib")
                            (setf lib (runtime-string-list-value slot field-name)
                                  lib-p t))
                           ((string= field-name "main")
                            (setf main (manifest-string-field slot field-name)
                                  main-p t))
                           ((string= field-name "entry")
                            (setf entry (manifest-string-field slot field-name)
                                  entry-p t))
                           (t
                            (module-fail :invalid-project-manifest
                                         (format nil "unknown project manifest field ~S"
                                                 field-name))))))
              (let* ((root (if root-value
                               (resolve-manifest-directory
                                directory-string root-value "root" nil)
                               directory-string))
                     (lib-roots
                       (mapcar (lambda (entry-path)
                                 (resolve-manifest-directory
                                  root entry-path "lib" nil))
                               lib))
                     (main-module
                       (when main
                         (manifest-module-path main "main" nil)))
                     (default-name (project-directory-name directory-string))
                     (search-roots
                       (append (list root) lib-roots (global-library-roots))))
                (make-project-config
                 :manifest-path manifest-file
                 :directory directory-string
                 :name (or name default-name)
                 :root root
                 :lib-roots lib-roots
                 :main-module main-module
                 :entry entry
                 :manifest-p t
                 :search-roots search-roots)))))))))

(defun load-project-config (root)
  (let* ((directory-string
           (root-directory-string
            (uiop:ensure-directory-pathname root)))
         (manifest-file
           (pathname (concatenate 'string directory-string "project.ctm"))))
    (if (probe-file manifest-file)
        (handler-case
            (evaluate-project-manifest manifest-file directory-string)
          (castam-elaboration-error (condition)
            (castam-elaboration-error-diagnostic condition))
          (lexer-error (condition)
            (lexer-error->diagnostic condition))
          (parser-error (condition)
            (parser-error->diagnostic condition))
          (erasure-error (condition)
            (erasure-error->diagnostic condition))
          (runtime-error (condition)
            (runtime-error->diagnostic condition))
          (core-type-error (condition)
            (core-type-error->diagnostic condition))
          (core-definition-error (condition)
            (core-definition-error->diagnostic condition))
          (core-eval-error (condition)
            (core-eval-error->diagnostic condition))
          (core-syntax-error (condition)
            (core-syntax-error->diagnostic condition)))
        (make-project-config
         :directory directory-string
         :name (project-directory-name directory-string)
         :root directory-string
         :lib-roots nil
         :main-module nil
         :entry nil
         :manifest-p nil
         :search-roots
         (append (list directory-string) (global-library-roots))))))

(defun resolve-project-check-arguments (root module search-roots
                                       &key (require-main nil))
  (let ((config (load-project-config root)))
    (when (diagnostic-p config)
      (return-from resolve-project-check-arguments
        (values nil nil nil config)))
    (let ((effective-module
            (or module
                (project-config-main-module config)
                (if (and (project-config-manifest-p config) require-main)
                    (module-fail
                     :missing-main
                     "project manifest has no main module")
                    "main")))
          (effective-roots
            (or search-roots (project-config-search-roots config))))
      (values config effective-module effective-roots nil))))

(defun check-project (root &key (module nil) search-roots)
  (handler-case
      (multiple-value-bind (config effective-module effective-roots diagnostic)
          (resolve-project-check-arguments root module search-roots)
        (if diagnostic
            diagnostic
            (check-project-internal
             (project-config-root config)
             effective-module effective-roots)))
    (castam-elaboration-error (condition)
      (castam-elaboration-error-diagnostic condition))
    (erasure-error (condition)
      (erasure-error->diagnostic condition))
    (runtime-error (condition)
      (runtime-error->diagnostic condition))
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
    (root &key (module nil) (entry nil) search-roots (args nil))
  (handler-case
      (multiple-value-bind (config effective-module effective-roots diagnostic)
          (resolve-project-check-arguments root module search-roots
                                           :require-main t)
        (if diagnostic
            diagnostic
            (let ((checked
                    (check-project-internal
                     (project-config-root config)
                     effective-module effective-roots)))
              (if (diagnostic-p checked)
                  checked
                  (let ((effective-entry
                          (or entry
                              (project-config-entry config)
                              (unless (project-config-manifest-p config)
                                "main"))))
                    (run-checked-program
                     checked effective-module effective-entry
                     :args args))))))
    (castam-elaboration-error (condition)
      (castam-elaboration-error-diagnostic condition))
    (erasure-error (condition)
      (erasure-error->diagnostic condition))
    (runtime-error (condition)
      (runtime-error->diagnostic condition))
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
