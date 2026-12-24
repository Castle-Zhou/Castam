(in-package #:castam)

(defstruct module-source
  name
  path
  surface
  dependencies
  (declarations nil)
  (oracles nil)
  (declaration-path nil)
  (declaration-source nil)
  (declaration-surface nil)
  (declaration-diagnostics nil)
  (declaration-standalone-p nil)
  (ffi-manifest nil)
  (source nil)
  (parse-diagnostics nil))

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
  (multiple-value-bind (overlay found-p)
      (source-store-overlay-read *source-store* path)
    (if found-p
        overlay
        (with-output-to-string (output)
          (with-open-file (input path
                                 :direction :input
                                 :external-format :utf-8
                                 :if-does-not-exist :error)
            (loop for line = (read-line input nil nil)
                  while line
                  do (write-string line output)
                     (terpri output)))))))

(defun parse-with-diagnostic-source (source thunk)
  (let ((*diagnostic-source* source))
    (handler-case
        (funcall thunk)
      (lexer-error (condition)
        (error 'castam-elaboration-error
               :diagnostic (lexer-error->diagnostic condition)))
      (parser-error (condition)
        (error 'castam-elaboration-error
               :diagnostic (parser-error->diagnostic condition))))))

(defun builtin-std-library-root ()
  (handler-case
      (asdf:system-relative-pathname "castam" "../../stdlib/")
    (error ()
      (merge-pathnames "std/" (or *compile-file-pathname* #p"./")))))

(defun std-module-path-p (module-path)
  (or (string= module-path "std")
      (and (>= (length module-path) 4)
           (string= "std/" module-path :end2 4))))

(defun resolve-module-source-path (search-roots module-path node)
  (validate-module-path module-path node)
  (when (string= module-path "std/prelude")
    (module-fail :reserved-module-name
                 "standard prelude is not an importable module"
                 :span (surface-span node)
                 :details (list :path module-path)))
  (when (std-module-path-p module-path)
    (let ((root (builtin-std-library-root)))
      (when (string= module-path "std")
        (module-fail :module-not-found
                     "standard library root is not a module"
                     :span (surface-span node)
                     :details (list :path module-path)))
      (let ((ctm (module-file-path
                  root (subseq module-path 4) ".ctm")))
        (when (source-exists-p ctm)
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
        (when (and (null implementation) (source-exists-p ctm))
          (setf implementation ctm
                declaration dctm
                binding ffi))))
    (when implementation
      (let ((existing-declaration
              (when (and declaration
                         (source-exists-p declaration))
                declaration))
            (existing-binding
              (when (and binding
                         (source-exists-p binding))
                binding)))
        (return-from resolve-module-source-path
          (values implementation existing-declaration existing-binding))))
    (dolist (root search-roots)
      (let ((dctm (module-file-path root module-path ".d.ctm"))
            (ffi (module-file-path root module-path ".ffi.ctm")))
        (when (source-exists-p ffi)
          (module-fail :missing-module-implementation
                       "FFI binding has no module implementation"
                       :span (surface-span node)
                       :details (list :path module-path
                                      :file (namestring ffi))))
        (when (source-exists-p dctm)
          (return-from resolve-module-source-path
            (values nil dctm nil)))))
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

(defun surface-import-node-for-path (surface path)
  (when surface
    (find-if
     (lambda (item)
       (cond
         ((surface-import-p item)
          (string= path (surface-import-path item)))
         ((surface-import-impl-p item)
          (string= path (surface-import-impl-path item)))
         (t nil)))
     (surface-program-items surface))))

(defun merge-module-dependencies
    (declaration-dependencies implementation-dependencies)
  (append declaration-dependencies
          (remove-if
           (lambda (dependency)
             (member dependency declaration-dependencies
                     :test #'string=))
           implementation-dependencies)))

(defun parse-declaration-file-source (declaration &key allow-exports)
  (let* ((source (read-source-file declaration))
         (*diagnostic-source* source)
         (*diagnostic-path* (namestring declaration)))
    (multiple-value-bind (surface parse-diagnostics)
        (parse-source-recovering source)
      (multiple-value-bind (declarations validation-diagnostics)
          (validate-declaration-items
           (surface-program-items surface)
           :allow-exports allow-exports)
        (values source
                surface
                declarations
                (normalize-diagnostics
                 (append parse-diagnostics
                         validation-diagnostics)))))))

(defun visit-module-dependency
    (search-roots dependency table order stack
     implementation-surface declaration-surface
     declaration-source declaration-path)
  (let ((node (surface-import-node-for-path
               implementation-surface dependency)))
    (if node
        (visit-module-source
         search-roots dependency table order stack node)
        (let ((*diagnostic-source* declaration-source)
              (*diagnostic-path* declaration-path))
          (visit-module-source
           search-roots dependency table order stack
           (surface-import-node-for-path
            declaration-surface dependency))))))

(defun visit-module-source
    (search-roots module-path table order stack &optional import-node)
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
       (let* ((node
                (or import-node
                    (make-surface-import :path module-path :span nil))))
         (multiple-value-bind (path declaration binding)
             (resolve-module-source-path search-roots module-path node)
           (let* ((source (and path (read-source-file path)))
                  (*diagnostic-source* source)
                  (*diagnostic-path* (and path (namestring path))))
             (multiple-value-bind (surface parse-diagnostics)
                 (if path
                     (parse-source-recovering source)
                     (values (make-surface-program :items nil :span nil)
                             nil))
               (multiple-value-bind
                     (declaration-source declaration-surface
                      declarations declaration-diagnostics)
                   (if declaration
                       (parse-declaration-file-source
                        declaration :allow-exports (null path))
                       (values nil nil nil nil))
                 (let* ((implementation-dependencies
                          (surface-module-dependencies surface))
                        (declaration-dependencies
                          (when declaration-surface
                            (surface-module-dependencies
                             declaration-surface)))
                        (dependencies
                          (merge-module-dependencies
                           declaration-dependencies
                           implementation-dependencies))
                        (oracle-declarations
                          (append
                           (surface-oracle-declarations declarations)
                           (surface-oracle-declarations
                            (surface-program-items surface)
                            declarations)))
                        (ffi-manifest
                          (cond
                            ((and (not path) oracle-declarations)
                             (module-fail
                              :missing-module-implementation
                              "declaration file has no module implementation"
                              :details (list :path module-path
                                             :file (namestring declaration))))
                            ((and oracle-declarations (not binding))
                             (module-fail
                              :missing-ffi-binding
                              "module oracle declarations have no FFI binding manifest"
                              :details (list :path module-path)))
                            (binding
                             (let* ((binding-source
                                      (read-source-file binding))
                                    (*diagnostic-source* binding-source)
                                    (*diagnostic-path* (namestring binding))
                                    (manifest
                                      (parse-with-diagnostic-source
                                       binding-source
                                       (lambda ()
                                         (parse-ffi-manifest-source
                                          binding-source)))))
                               (validate-ffi-manifest
                                manifest oracle-declarations
                                (namestring binding))))
                            (t nil))))
                   (setf (gethash module-path table) :loading)
                   (dolist (dependency dependencies)
                     (setf order
                           (visit-module-dependency
                            search-roots dependency table order
                            (cons module-path stack)
                            surface declaration-surface
                            declaration-source
                            (when declaration
                              (namestring declaration)))))
                   (setf (gethash module-path table) :done)
                   (nconc
                    order
                    (list
                     (make-module-source
                      :name module-path
                      :path path
                      :surface surface
                      :dependencies dependencies
                      :declarations declarations
                      :oracles oracle-declarations
                      :declaration-path
                      (when declaration (namestring declaration))
                      :declaration-source declaration-source
                      :declaration-surface declaration-surface
                      :declaration-diagnostics declaration-diagnostics
                      :declaration-standalone-p (null path)
                      :ffi-manifest ffi-manifest
                      :source source
                      :parse-diagnostics parse-diagnostics)))))))))))))

(defun module-source-defined-names (source)
  (let ((names nil))
    (dolist (item (surface-program-items
                   (module-source-surface source)))
      (dolist (name (surface-top-level-defined-names item))
        (pushnew name names :test #'string=)))
    (dolist (item (module-source-declarations source))
      (dolist (name (surface-top-level-defined-names item))
        (pushnew name names :test #'string=)))
    names))

(defun module-source-analysis-path (source)
  (if (module-source-declaration-standalone-p source)
      (module-source-declaration-path source)
      (let ((path (module-source-path source)))
        (when path (namestring path)))))

(defun module-source-analysis-source (source)
  (if (module-source-declaration-standalone-p source)
      (module-source-declaration-source source)
      (module-source-source source)))

(defun module-source-analysis-surface (source)
  (if (module-source-declaration-standalone-p source)
      (module-source-declaration-surface source)
      (module-source-surface source)))

(defstruct module-analysis-cache-entry
  key
  diagnostics
  interface
  definitions
  semantic-info
  oracle-bindings
  erased-definitions)

(defvar *module-analysis-cache* (make-hash-table :test #'equal))
(defvar *module-analysis-cache-hits* 0)
(defvar *module-analysis-cache-misses* 0)

(defun build-module-erased-definition-cache (checked)
  (let ((owner-table (make-hash-table :test #'eq))
        (cache-table (make-hash-table :test #'eq))
        (runtime-defs (or (checked-program-runtime-definitions checked)
                          (checked-program-definitions checked)))
        (runtime-set (make-hash-table :test #'eq)))
    (dolist (def runtime-defs)
      (setf (gethash def runtime-set) t))
    (maphash (lambda (k entry)
               (declare (ignore k))
               (let ((entry-erased
                       (module-analysis-cache-entry-erased-definitions entry)))
                 (dolist (def (module-analysis-cache-entry-definitions entry))
                   (when (gethash def runtime-set)
                     (setf (gethash def owner-table) entry)
                     (when entry-erased
                       (let ((val (gethash def entry-erased)))
                         (when val
                           (setf (gethash def cache-table) val))))))))
             *module-analysis-cache*)
    (values cache-table owner-table)))

(defun commit-module-erased-definition-cache (cache-table owner-table)
  (maphash (lambda (def entry)
             (let ((val (gethash def cache-table)))
               (when val
                 (let ((entry-table
                         (or (module-analysis-cache-entry-erased-definitions entry)
                             (setf (module-analysis-cache-entry-erased-definitions entry)
                                   (make-hash-table :test #'eq)))))
                   (setf (gethash def entry-table) val)))))
           owner-table))

(defun module-analysis-fingerprint (source fingerprints)
  (let ((path (module-source-analysis-path source)))
    (list (module-source-name source)
          (when path (source-path-key path))
          (module-source-source source)
          (mapcar (lambda (dependency)
                    (gethash dependency fingerprints))
                  (module-source-dependencies source))
          (module-source-declaration-path source)
          (module-source-declaration-source source)
          (module-source-declaration-standalone-p source)
          (format nil "~S" (module-source-declarations source))
          (format nil "~S" (module-source-ffi-manifest source)))))

(defun elaborate-module-cached
    (source imports prior-definitions failed-imports fingerprint
     &key (use-cache-p t))
  (let* ((name (module-source-name source))
         (analysis-path (module-source-analysis-path source))
         (cache-key (cons name
                          (when analysis-path
                            (source-path-key analysis-path))))
         (entry (and use-cache-p
                     (gethash cache-key *module-analysis-cache*))))
    (if (and entry
             (equal fingerprint (module-analysis-cache-entry-key entry)))
        (progn
          (incf *module-analysis-cache-hits*)
          (values nil
                  (module-analysis-cache-entry-interface entry)
                  (module-analysis-cache-entry-diagnostics entry)
                  (module-analysis-cache-entry-semantic-info entry)
                  (module-analysis-cache-entry-definitions entry)
                  (module-analysis-cache-entry-oracle-bindings entry)))
        (progn
          (incf *module-analysis-cache-misses*)
          (let ((*diagnostic-source*
                  (module-source-analysis-source source))
                (*diagnostic-path* analysis-path))
            (multiple-value-bind (checked interface diagnostics semantic-info)
                (elaborate-program-recovering
                 (module-source-surface source)
                 :module-name name
                 :module-imports imports
                 :prior-definitions prior-definitions
                 :declarations (module-source-declarations source)
                 :declaration-source
                 (module-source-declaration-source source)
                 :declaration-path
                 (module-source-declaration-path source)
                 :declaration-standalone-p
                 (module-source-declaration-standalone-p source)
                 :ffi-manifest (module-source-ffi-manifest source)
                 :failed-module-imports failed-imports)
              (let* ((all-diagnostics
                       (append
                        (module-source-declaration-diagnostics source)
                        diagnostics))
                     (definitions
                       (when checked
                         (remove-if
                          (lambda (definition)
                            (module-prefix-p
                             (core-definition-id definition) "std"))
                          (checked-program-runtime-definitions checked))))
                     (oracle-bindings
                       (module-oracle-bindings
                        name
                        (module-source-oracles source)
                        (module-source-ffi-manifest source))))
                (when (and use-cache-p
                           (null all-diagnostics)
                           (null failed-imports))
                  (setf (gethash cache-key *module-analysis-cache*)
                        (make-module-analysis-cache-entry
                         :key fingerprint
                         :diagnostics nil
                         :interface interface
                         :definitions definitions
                         :semantic-info semantic-info
                         :oracle-bindings oracle-bindings)))
                (values checked interface all-diagnostics semantic-info
                        definitions oracle-bindings))))))))

(defun analyze-project-internal (root module-name search-roots)
  (handler-case
      (let* ((roots (or search-roots (list root)))
             (table (make-hash-table :test #'equal))
             (order (visit-module-source roots module-name table nil nil))
             (prior-definitions nil)
             (interfaces (make-hash-table :test #'equal))
             (oracle-bindings nil)
             (diagnostics nil)
             (fingerprints (make-hash-table :test #'equal))
             (module-infos nil)
             (failed-modules (make-hash-table :test #'equal))
             (failed-module-names (make-hash-table :test #'equal))
             (final-checked nil)
             (final-interface nil)
             (final-semantic-info nil))
        (dolist (source order)
          (let* ((name (module-source-name source))
                 (source-path (module-source-analysis-path source))
                 (parse-diagnostics
                   (module-source-parse-diagnostics source))
                 (dependencies
                   (module-source-dependencies source))
                 (failed-imports
                   (loop for dependency in dependencies
                         when (gethash dependency failed-modules)
                           collect (cons dependency
                                         (gethash dependency
                                                  failed-module-names))))
                 (fingerprint
                   (module-analysis-fingerprint source fingerprints)))
            (setf (gethash name fingerprints) fingerprint)
            (if parse-diagnostics
                (progn
                  (setf diagnostics
                        (append diagnostics parse-diagnostics))
                  (setf (gethash name failed-modules) t
                        (gethash name failed-module-names)
                        (module-source-defined-names source)))
                (let ((imports
                        (mapcar (lambda (dependency)
                                  (cons dependency
                                        (gethash dependency interfaces)))
                                dependencies)))
                  (multiple-value-bind
                        (checked interface module-diagnostics semantic-info
                         definitions module-oracle-bindings)
                      (elaborate-module-cached
                       source imports prior-definitions failed-imports
                       fingerprint
                       :use-cache-p (not (string= name module-name)))
                    (when semantic-info
                      (push (make-workspace-module-info
                             :name name
                             :path source-path
                             :source (module-source-analysis-source source)
                             :semantic-info semantic-info
                             :interface
                             (unless (or module-diagnostics failed-imports)
                               interface))
                            module-infos))
                    (setf diagnostics
                          (append diagnostics module-diagnostics))
                    (if (or module-diagnostics failed-imports)
                        (progn
                          (setf (gethash name failed-modules) t
                                (gethash name failed-module-names)
                                (module-source-defined-names source))
                          (when (string= name module-name)
                            (setf final-semantic-info semantic-info)))
                        (progn
                          (when (string= name module-name)
                            (setf final-checked checked
                                  final-interface interface
                                  final-semantic-info semantic-info))
                          (setf (gethash name interfaces) interface
                                prior-definitions definitions
                                oracle-bindings
                                (append oracle-bindings
                                        module-oracle-bindings)))))))))
        (when final-checked
          (setf (checked-program-oracles final-checked) oracle-bindings)
          (let ((sources nil))
            (dolist (source order)
              (push (cons (module-source-name source)
                          (cons (module-source-analysis-path source)
                                (module-source-analysis-source source)))
                    sources))
            (when (and (boundp '*prelude-source*) *prelude-source*)
              (push (cons "std"
                          (cons "stdlib/prelude.ctm" *prelude-source*))
                    sources))
            (setf (checked-program-module-sources final-checked)
                  (nreverse sources))))
        (let* ((target
                 (find module-name order
                       :key #'module-source-name :test #'string=))
               (normalized (normalize-diagnostics diagnostics)))
          (make-analysis-result
           :module-name module-name
           :source (when target
                     (module-source-analysis-source target))
           :path (when target
                   (module-source-analysis-path target))
           :surface (when target
                      (module-source-analysis-surface target))
           :checked-program (unless normalized final-checked)
           :interface (unless normalized final-interface)
           :diagnostics normalized
           :semantic-info
           (or final-semantic-info
               (make-semantic-info :module-name module-name))
           :workspace-modules (nreverse module-infos))))
    (error (condition)
      (let ((diagnostic (condition->diagnostic condition)))
        (if diagnostic
            (make-analysis-result
             :module-name module-name
             :diagnostics (list diagnostic)
             :semantic-info (make-semantic-info :module-name module-name))
            (error condition))))))

(defun check-project-internal (root module-name search-roots)
  (let ((result (analyze-project-internal root module-name search-roots)))
    (if (analysis-result-diagnostics result)
        (first (analysis-result-diagnostics result))
        (values (analysis-result-checked-program result)
                (analysis-result-interface result)))))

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
        (multiple-value-bind (module-cache owner-table)
            (build-module-erased-definition-cache checked)
          (let* ((erased (erase-program checked :definition-cache module-cache))
                 (erased-definition
                   (find "project:$export"
                         (erased-program-definitions erased)
                         :key #'erased-definition-id :test #'string=)))
            (commit-module-erased-definition-cache module-cache owner-table)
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
                 :search-roots search-roots))))))))))

(defun load-project-config (root)
  (let* ((directory-string
           (root-directory-string
            (uiop:ensure-directory-pathname root)))
         (manifest-file
           (pathname (concatenate 'string directory-string "project.ctm"))))
    (if (source-exists-p manifest-file)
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

(defun analyze-project (root &key (module nil) search-roots source-store)
  (let ((*source-store* source-store))
    (handler-case
        (multiple-value-bind (config effective-module effective-roots
                              diagnostic)
            (resolve-project-check-arguments root module search-roots)
          (if diagnostic
              (make-analysis-result
               :module-name (or module "main")
               :diagnostics (list diagnostic)
               :semantic-info
               (make-semantic-info :module-name (or module "main")))
              (analyze-project-internal
               (project-config-root config)
               effective-module effective-roots)))
      (error (condition)
        (let ((diagnostic (condition->diagnostic condition)))
          (if diagnostic
              (make-analysis-result
               :module-name (or module "main")
               :diagnostics (list diagnostic)
               :semantic-info
               (make-semantic-info :module-name (or module "main")))
              (error condition)))))))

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
                    (multiple-value-bind (module-cache owner-table)
                        (build-module-erased-definition-cache checked)
                      (unwind-protect
                           (run-checked-program
                            checked effective-module effective-entry
                            :args args
                            :definition-cache module-cache)
                        (commit-module-erased-definition-cache
                         module-cache owner-table))))))))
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

(defun entry-file-pathname (path)
  (let ((pathname (pathname path)))
    (unless (uiop:absolute-pathname-p pathname)
      (setf pathname (merge-pathnames pathname (uiop:getcwd))))
    (unless (source-exists-p pathname)
      (module-fail :entry-file-not-found
                   (format nil "entry file ~S was not found" path)
                   :details (list :file (namestring pathname))))
    (when (uiop:directory-exists-p pathname)
      (module-fail :invalid-entry-file
                   (format nil "entry file ~S is a directory" path)
                   :details (list :file (namestring pathname))))
    (let* ((true (if (probe-file pathname)
                     (truename pathname)
                     (pathname (source-path-key pathname))))
           (name (file-namestring true))
           (length (length name)))
      (when (or (< length 4)
                (not (string= ".ctm" name :start2 (- length 4)))
                (and (>= length 8)
                     (string= ".ffi.ctm" name :start2 (- length 8))))
        (module-fail :invalid-entry-file
                     (format nil
                             "entry file ~S must be a .ctm module file"
                             path)
                     :details (list :file (namestring true))))
      true)))

(defun entry-file-within-root-p (file root)
  (let ((root-pathname
          (uiop:ensure-directory-pathname root)))
    (when (uiop:directory-exists-p root-pathname)
      (let ((file-name (namestring (truename file)))
            (root-name (namestring (truename root-pathname))))
        (and (>= (length file-name) (length root-name))
             (string= root-name file-name
                      :end2 (length root-name)))))))

(defun entry-file-base-name (name)
  (let ((length (length name)))
    (cond
      ((and (>= length 6)
            (string= ".d.ctm" name :start2 (- length 6)))
       (subseq name 0 (- length 6)))
      ((and (>= length 4)
            (string= ".ctm" name :start2 (- length 4)))
       (subseq name 0 (- length 4)))
      (t name))))

(defun module-implementation-sibling-path (file)
  (let ((name (namestring file)))
    (let ((length (length name)))
      (when (and (>= length 6)
                 (string= ".d.ctm" name :start2 (- length 6)))
        (pathname
         (concatenate 'string
                      (subseq name 0 (- length 6))
                      ".ctm"))))))

(defun entry-file-module-name (file root-string)
  (let* ((file-name (namestring (truename file)))
         (root-name (namestring
                     (truename (uiop:ensure-directory-pathname root-string))))
         (relative (subseq file-name (length root-name))))
    (entry-file-base-name relative)))

(defun bare-entry-file-context (file)
  (let* ((directory (uiop:pathname-directory-pathname file))
         (name (file-namestring file))
         (module-name (entry-file-base-name name))
         (root (root-directory-string directory)))
    (list :root root
          :module module-name
          :file file
          :search-roots (append (list root) (global-library-roots))
          :entry nil)))

(defun resolve-entry-file-context (path)
  (let* ((file (entry-file-pathname path))
         (cwd (uiop:getcwd))
         (manifest-file (merge-pathnames "project.ctm" cwd)))
    (if (source-exists-p manifest-file)
        (let ((config (load-project-config cwd)))
          (cond
            ((diagnostic-p config)
             (values nil config))
            ((and (project-config-manifest-p config)
                  (entry-file-within-root-p
                   file (project-config-root config)))
             (let ((root (project-config-root config)))
               (values
                (list :root root
                      :module (entry-file-module-name file root)
                      :file file
                      :search-roots (project-config-search-roots config)
                      :entry (project-config-entry config))
                nil)))
            (t
             (values (bare-entry-file-context file) nil))))
        (values (bare-entry-file-context file) nil))))

(defun analyze-file (path &key search-roots source-store)
  (let ((*source-store* source-store))
    (handler-case
        (multiple-value-bind (context diagnostic)
            (resolve-entry-file-context path)
          (if diagnostic
              (make-analysis-result
               :module-name "main"
               :path (namestring (pathname path))
               :diagnostics (list (if (diagnostic-p diagnostic)
                                      diagnostic
                                      (or (condition->diagnostic diagnostic)
                                          diagnostic)))
               :semantic-info (make-semantic-info :module-name "main"))
              (analyze-project-internal
               (getf context :root)
               (getf context :module)
               (or search-roots (getf context :search-roots)))))
      (error (condition)
        (let ((diagnostic (condition->diagnostic condition)))
          (if diagnostic
              (make-analysis-result
               :module-name "main"
               :path (namestring (pathname path))
               :diagnostics (list diagnostic)
               :semantic-info (make-semantic-info :module-name "main"))
              (error condition)))))))

(defun check-file (path &key search-roots)
  (handler-case
      (multiple-value-bind (context diagnostic)
          (resolve-entry-file-context path)
        (if diagnostic
            diagnostic
            (check-project-internal
             (getf context :root)
             (getf context :module)
             (or search-roots (getf context :search-roots)))))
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

(defun run-file (path &key (entry nil) search-roots (args nil))
  (handler-case
      (multiple-value-bind (context diagnostic)
          (resolve-entry-file-context path)
        (if diagnostic
            diagnostic
            (let* ((root (getf context :root))
                   (module-name (getf context :module))
                   (file (getf context :file))
                   (implementation
                     (and file
                          (module-implementation-sibling-path file)))
                   (roots (or search-roots (getf context :search-roots))))
              (when (and implementation
                         (not (source-exists-p implementation)))
                (module-fail
                 :invalid-entry-file
                 "declaration file has no runnable module implementation"
                 :details (list :file (namestring file))))
              (multiple-value-bind (checked interface)
                  (check-project-internal root module-name roots)
                (if (diagnostic-p checked)
                    checked
                    (let* ((manifest-entry (getf context :entry))
                           (has-export
                             (not (null
                                   (module-interface-export-core interface))))
                           (effective-entry
                             (or entry
                                 manifest-entry
                                 (unless has-export "main"))))
                      (run-checked-program
                       checked module-name effective-entry
                       :args args)))))))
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

(defun make-analysis-from-elaboration
    (program module-name root-path checked interface diagnostics semantic-info
     &key source workspace-modules)
  (let ((normalized (normalize-diagnostics diagnostics)))
    (make-analysis-result
     :module-name module-name
     :source (or source *diagnostic-source*)
     :path root-path
     :surface program
     :checked-program (unless normalized checked)
     :interface (unless normalized interface)
     :diagnostics normalized
     :semantic-info
     (or semantic-info (make-semantic-info :module-name module-name))
     :workspace-modules workspace-modules)))

(defun module-declaration-sibling-path (path)
  (when path
    (let ((name (namestring path)))
      (when (and (>= (length name) 4)
                 (string= ".ctm" name :start2 (- (length name) 4))
                 (not (and (>= (length name) 6)
                           (string= ".d.ctm" name
                                    :start2 (- (length name) 6))))
                 (not (and (>= (length name) 8)
                           (string= ".ffi.ctm" name
                                    :start2 (- (length name) 8)))))
        (concatenate 'string
                     (subseq name 0 (- (length name) 4))
                     ".d.ctm")))))

(defun read-project-declaration-overlay (path)
  (let ((declaration-path (module-declaration-sibling-path path)))
    (when (and declaration-path (source-exists-p declaration-path))
      (let* ((source (read-source-file declaration-path))
             (*diagnostic-source* source)
             (*diagnostic-path* declaration-path))
        (multiple-value-bind (surface parse-diagnostics)
            (parse-source-recovering source)
          (multiple-value-bind (declarations validation-diagnostics)
              (validate-declaration-items
               (surface-program-items surface)
               :allow-exports nil)
            (values source
                    surface
                    declarations
                    (normalize-diagnostics
                     (append parse-diagnostics
                             validation-diagnostics))
                    declaration-path)))))))

(defun source-path-directory-root (path)
  (when path
    (handler-case
        (root-directory-string
         (uiop:pathname-directory-pathname
          (uiop:ensure-absolute-pathname
           (uiop:ensure-pathname path))))
      (error () nil))))

(defun project-config-analysis-search-roots
    (config path search-roots)
  (or search-roots
      (let ((roots (project-config-search-roots config)))
        (if (project-config-manifest-p config)
            roots
            (let ((directory (source-path-directory-root path)))
              (if (and directory
                       (not (member directory roots :test #'string=)))
                  (cons directory roots)
                  roots))))))

(defun analyze-program-in-project
    (program module-name root &key search-roots source-store path
                                        parse-diagnostics)
  (let ((*source-store* source-store))
    (handler-case
        (multiple-value-bind
              (declaration-source declaration-surface declarations
               declaration-diagnostics declaration-path)
            (read-project-declaration-overlay path)
          (let* ((declaration-dependencies
                   (when declaration-surface
                     (surface-module-dependencies declaration-surface)))
                 (implementation-dependencies
                   (surface-module-dependencies program))
                 (dependencies
                   (merge-module-dependencies
                    declaration-dependencies
                    implementation-dependencies)))
            (if (null dependencies)
                (multiple-value-bind (checked interface diagnostics semantic-info)
                    (let ((*diagnostic-path* path))
                      (elaborate-program-recovering
                       program
                       :module-name module-name
                       :declarations declarations
                       :declaration-source declaration-source
                       :declaration-path declaration-path))
                  (let* ((all-diagnostics
                           (append parse-diagnostics
                                   declaration-diagnostics
                                   diagnostics))
                         (semantic-info
                           (or semantic-info
                               (make-semantic-info :module-name module-name))))
                    (make-analysis-from-elaboration
                     program module-name path checked interface
                     all-diagnostics semantic-info
                     :workspace-modules
                     (list
                      (make-workspace-module-info
                       :name module-name
                       :path path
                       :source (or *diagnostic-source* "")
                       :semantic-info semantic-info
                       :interface (unless all-diagnostics interface))))))
                (let* ((base-root
                         (uiop:ensure-directory-pathname
                          (or root (uiop:getcwd))))
                       (base-root
                         (if (uiop:absolute-pathname-p base-root)
                             base-root
                             (merge-pathnames base-root (uiop:getcwd))))
                       (config (load-project-config base-root)))
                  (if (diagnostic-p config)
                      (make-analysis-from-elaboration
                       program module-name path nil nil
                       (append parse-diagnostics
                               declaration-diagnostics
                               (list config))
                       nil)
                      (let* ((effective-roots
                               (project-config-analysis-search-roots
                                config path search-roots))
                             (table (make-hash-table :test #'equal))
                             (order nil))
                        (let ((*diagnostic-path* path))
                          (dolist (dependency dependencies)
                            (setf order
                                  (visit-module-dependency
                                   effective-roots dependency table order nil
                                   program declaration-surface
                                   declaration-source declaration-path))))
                        (let ((prior-definitions nil)
                              (interfaces (make-hash-table :test #'equal))
                              (oracle-bindings nil)
                              (diagnostics nil)
                              (fingerprints (make-hash-table :test #'equal))
                              (module-infos nil)
                              (failed-modules
                                (make-hash-table :test #'equal))
                              (failed-module-names
                                (make-hash-table :test #'equal)))
                          (dolist (source order)
                            (let* ((name (module-source-name source))
                                   (source-path (module-source-path source))
                                   (parse-diagnostics
                                     (module-source-parse-diagnostics source))
                                   (deps
                                     (module-source-dependencies source))
                                   (failed-imports
                                     (loop for dependency in deps
                                           when (gethash dependency failed-modules)
                                             collect
                                             (cons dependency
                                                   (gethash dependency
                                                            failed-module-names))))
                                   (fingerprint
                                     (module-analysis-fingerprint
                                      source fingerprints)))
                              (setf (gethash name fingerprints) fingerprint)
                              (if parse-diagnostics
                                  (progn
                                    (setf diagnostics
                                          (append diagnostics
                                                  parse-diagnostics))
                                    (setf (gethash name failed-modules) t
                                          (gethash name failed-module-names)
                                          (module-source-defined-names source)))
                                  (let ((imports
                                          (mapcar
                                           (lambda (dependency)
                                             (cons dependency
                                                   (gethash dependency
                                                            interfaces)))
                                           deps)))
                                    (multiple-value-bind
                                          (checked interface module-diagnostics
                                           semantic-info definitions
                                           module-oracle-bindings)
                                        (elaborate-module-cached
                                         source imports prior-definitions
                                         failed-imports fingerprint)
                                      (when semantic-info
                                        (push
                                         (make-workspace-module-info
                                          :name name
                                          :path source-path
                                          :source (module-source-source source)
                                          :semantic-info semantic-info
                                          :interface
                                          (unless (or module-diagnostics
                                                      failed-imports)
                                            interface))
                                         module-infos))
                                      (setf diagnostics
                                            (append diagnostics
                                                    module-diagnostics))
                                      (if (or module-diagnostics
                                              failed-imports)
                                          (setf (gethash name failed-modules)
                                                t
                                                (gethash name failed-module-names)
                                                (module-source-defined-names
                                                 source))
                                          (setf
                                           (gethash name interfaces) interface
                                           prior-definitions definitions
                                           oracle-bindings
                                           (append
                                            oracle-bindings
                                            module-oracle-bindings))))))))
                          (let* ((imports
                                   (mapcar
                                    (lambda (dependency)
                                      (cons dependency
                                            (gethash dependency interfaces)))
                                    dependencies))
                                 (failed-imports
                                   (loop for dependency in dependencies
                                         when (gethash dependency failed-modules)
                                           collect
                                           (cons dependency
                                                 (gethash dependency
                                                          failed-module-names)))))
                            (multiple-value-bind
                                  (checked interface module-diagnostics
                                   semantic-info)
                                (elaborate-program-recovering
                                 program
                                 :module-name module-name
                                 :module-imports imports
                                 :prior-definitions prior-definitions
                                 :declarations declarations
                                 :declaration-source declaration-source
                                 :declaration-path declaration-path
                                 :failed-module-imports failed-imports)
                              (let* ((all
                                       (append diagnostics
                                               parse-diagnostics
                                               declaration-diagnostics
                                               module-diagnostics))
                                     (semantic-info
                                       (or semantic-info
                                           (make-semantic-info
                                            :module-name module-name)))
                                     (workspace-modules
                                       (append
                                        (nreverse module-infos)
                                        (list
                                         (make-workspace-module-info
                                          :name module-name
                                          :path path
                                          :source
                                          (or *diagnostic-source* "")
                                          :semantic-info semantic-info
                                          :interface
                                          (unless (or all failed-imports)
                                            interface))))))
                                (unless (or all failed-imports)
                                  (setf (checked-program-oracles checked)
                                        oracle-bindings))
                                (make-analysis-from-elaboration
                                 program module-name path checked interface
                                 all semantic-info
                                 :workspace-modules workspace-modules)))))))))))
      (error (condition)
        (let ((diagnostic (condition->diagnostic condition)))
          (if diagnostic
              (make-analysis-from-elaboration
               program module-name path nil nil
               (append parse-diagnostics (list diagnostic)) nil)
              (error condition)))))))

(defun check-program-in-project (program module-name root &key search-roots)
  (let ((result
          (analyze-program-in-project
           program module-name root :search-roots search-roots)))
    (if (analysis-result-diagnostics result)
        (first (analysis-result-diagnostics result))
        (analysis-result-checked-program result))))

(defstruct interface-difference
  code
  message
  (caller-impact :none)
  (implementer-impact :none)
  details)

(defun interface-difference-breaking-p (difference)
  (or (eq (interface-difference-caller-impact difference) :breaking)
      (eq (interface-difference-implementer-impact difference) :breaking)))

(defun core-type-key (term)
  (when term
    (strip-binder-names-from-sexpr (core-term->s-expression term))))

(defun core-method-signature-key (term)
  (when term
    (let ((key (core-type-key term)))
      (if (and (consp key)
               (eq (first key) :pi-group)
               (>= (length key) 4))
          (append (subseq key 0 3)
                  (list nil)
                  (subseq key 4))
          key))))

(defun interface-method-total-p (method)
  (let ((type-core (interface-method-type-core method)))
    (and (core-pi-group-p type-core)
         (core-pi-group-total-p type-core))))

(defun body-choice-specs (term)
  (cond
    ((core-choice-p term)
     (core-choice-constructors term))
    ((core-lam-group-p term)
     (body-choice-specs (core-lam-group-body term)))
    (t nil)))

(defun definition-constructor-summary (definition)
  (when definition
    (let ((specs (body-choice-specs (core-definition-body definition))))
      (mapcar (lambda (spec)
                (list (core-constructor-spec-name spec)
                      (mapcar #'core-term->s-expression
                              (core-constructor-spec-payload-types spec))
                      (copy-list
                       (core-constructor-spec-payload-multiplicities spec))
                      (not (null (core-constructor-spec-unique-id spec)))))
              specs))))

(defun make-difference
    (code message &key (caller-impact :none)
                      (implementer-impact :none)
                      details)
  (make-interface-difference
   :code code
   :message message
   :caller-impact caller-impact
   :implementer-impact implementer-impact
   :details details))

(defun compare-exported-definitions (name old-definition new-definition)
  (let ((differences nil))
    (flet ((add (code message &key (caller-impact :none)
                                     (implementer-impact :none)
                                     details)
             (push (make-difference
                    code message
                    :caller-impact caller-impact
                    :implementer-impact implementer-impact
                    :details details)
                   differences)))
      (unless (equal (core-definition-kind old-definition)
                     (core-definition-kind new-definition))
        (add :definition-kind-changed
             (format nil "exported definition ~S changed kind" name)
             :caller-impact :breaking
             :implementer-impact :breaking
             :details (list :name name
                            :old-kind (core-definition-kind old-definition)
                            :new-kind (core-definition-kind new-definition))))
      (unless (equal (core-type-key
                      (core-definition-signature old-definition))
                     (core-type-key
                      (core-definition-signature new-definition)))
        (add :signature-changed
             (format nil "exported definition ~S changed type" name)
             :caller-impact :breaking
             :implementer-impact :breaking
             :details (list :name name)))
      (let ((old-total (core-definition-total-p old-definition))
            (new-total (core-definition-total-p new-definition)))
        (cond
          ((and old-total (not new-total))
           (add :total-lost
                (format nil "exported definition ~S lost its total guarantee"
                        name)
                :caller-impact :breaking
                :details (list :name name)))
          ((and (not old-total) new-total)
           (add :total-gained
                (format nil "exported definition ~S gained a total guarantee"
                        name)
                :caller-impact :compatible
                :details (list :name name)))))
      (let ((old-constructors (definition-constructor-summary old-definition))
            (new-constructors (definition-constructor-summary new-definition)))
        (when (or old-constructors new-constructors)
          (dolist (old-constructor old-constructors)
            (let* ((constructor-name (first old-constructor))
                   (new-constructor
                     (find constructor-name new-constructors
                           :key #'first :test #'string=)))
              (cond
                ((null new-constructor)
                 (add :constructor-removed
                      (format nil "constructor ~S was removed from ~S"
                              constructor-name name)
                      :caller-impact :breaking
                      :implementer-impact :breaking
                      :details (list :name name
                                     :constructor constructor-name)))
                ((not (equal old-constructor new-constructor))
                 (add :constructor-changed
                      (format nil "constructor ~S changed payload in ~S"
                              constructor-name name)
                      :caller-impact :breaking
                      :implementer-impact :breaking
                      :details (list :name name
                                     :constructor constructor-name))))))
          (dolist (new-constructor new-constructors)
            (unless (find (first new-constructor) old-constructors
                          :key #'first :test #'string=)
              (add :constructor-added
                   (format nil "constructor ~S was added to ~S"
                           (first new-constructor) name)
                   :caller-impact :breaking
                   :implementer-impact :compatible
                   :details (list :name name
                                  :constructor (first new-constructor))))))))
    (nreverse differences)))

(defun compare-interface-infos (old-interface new-interface)
  (let ((differences nil))
    (flet ((add (code message &key (caller-impact :none)
                                     (implementer-impact :none)
                                     details)
             (push (make-difference
                    code message
                    :caller-impact caller-impact
                    :implementer-impact implementer-impact
                    :details details)
                   differences)))
      (let ((old-methods (interface-info-methods old-interface))
            (new-methods (interface-info-methods new-interface)))
        (dolist (old-method old-methods)
          (let* ((name (interface-method-name old-method))
                 (new-method
                   (find name new-methods
                         :key #'interface-method-name :test #'string=)))
            (cond
              ((null new-method)
               (add :interface-method-removed
                    (format nil "interface method ~S was removed from ~S"
                            name (interface-info-name old-interface))
                    :caller-impact :breaking
                    :implementer-impact :compatible
                    :details (list :interface (interface-info-name old-interface)
                                   :method name)))
              (t
               (let ((old-total (interface-method-total-p old-method))
                     (new-total (interface-method-total-p new-method)))
                 (cond
                   ((and old-total (not new-total))
                    (add :interface-total-removed
                         (format nil "interface method ~S lost a total requirement"
                                 name)
                         :caller-impact :breaking
                         :implementer-impact :compatible
                         :details (list :interface
                                        (interface-info-name old-interface)
                                        :method name)))
                   ((and (not old-total) new-total)
                    (add :interface-total-added
                         (format nil "interface method ~S gained a total requirement"
                                 name)
                         :caller-impact :compatible
                         :implementer-impact :breaking
                         :details (list :interface
                                        (interface-info-name old-interface)
                                        :method name)))))
               (unless (equal
                        (core-method-signature-key
                         (interface-method-type-core old-method))
                        (core-method-signature-key
                         (interface-method-type-core new-method)))
                 (add :interface-method-changed
                      (format nil "interface method ~S changed type in ~S"
                              name (interface-info-name old-interface))
                      :caller-impact :breaking
                      :implementer-impact :breaking
                      :details (list :interface
                                     (interface-info-name old-interface)
                                     :method name)))))))
        (dolist (new-method new-methods)
          (unless (find (interface-method-name new-method) old-methods
                        :key #'interface-method-name :test #'string=)
            (add :interface-method-added
                 (format nil "interface method ~S was added to ~S"
                         (interface-method-name new-method)
                         (interface-info-name new-interface))
                 :caller-impact :compatible
                 :implementer-impact :breaking
                 :details (list :interface (interface-info-name new-interface)
                                :method (interface-method-name new-method)))))))
    (nreverse differences)))

(defun compare-module-interfaces-internal
    (old-checked old-interface new-checked new-interface)
  (let ((differences nil)
        (old-env (checked-program-global-env old-checked))
        (new-env (checked-program-global-env new-checked))
        (old-exports (module-interface-exports old-interface))
        (new-exports (module-interface-exports new-interface)))
    (dolist (entry old-exports)
      (let ((name (car entry))
            (old-id (cdr entry))
            (new-id (cdr (assoc (car entry) new-exports :test #'string=))))
        (cond
          ((null new-id)
           (push (make-interface-difference
                  :code :export-removed
                  :message (format nil "exported name ~S was removed" name)
                  :caller-impact :breaking
                  :implementer-impact :breaking
                  :details (list :name name))
                 differences))
          (old-id
           (let ((old-definition (lookup-core-definition old-env old-id))
                 (new-definition (lookup-core-definition new-env new-id)))
             (when (and old-definition new-definition)
               (setf differences
                     (append (compare-exported-definitions
                              name old-definition new-definition)
                             differences))))))))
    (dolist (entry new-exports)
      (unless (assoc (car entry) old-exports :test #'string=)
        (push (make-interface-difference
               :code :export-added
               :message (format nil "exported name ~S was added" (car entry))
               :caller-impact :compatible
               :implementer-impact :compatible
               :details (list :name (car entry)))
              differences)))
    (let ((old-interfaces (module-interface-interfaces old-interface))
          (new-interfaces (module-interface-interfaces new-interface)))
      (dolist (old-entry old-interfaces)
        (let* ((id (interface-info-id old-entry))
               (new-entry
                 (find id new-interfaces
                       :key #'interface-info-id :test #'string=)))
          (if (null new-entry)
              (push (make-interface-difference
                     :code :interface-removed
                     :message (format nil "exported interface ~A was removed"
                                      (interface-info-name old-entry))
                     :caller-impact :breaking
                     :implementer-impact :breaking
                     :details (list :interface (interface-info-name old-entry)))
                    differences)
              (setf differences
                    (append (compare-interface-infos old-entry new-entry)
                            differences)))))
      (dolist (new-entry new-interfaces)
        (unless (find (interface-info-id new-entry) old-interfaces
                      :key #'interface-info-id :test #'string=)
          (push (make-interface-difference
                 :code :interface-added
                 :message (format nil "exported interface ~A was added"
                                  (interface-info-name new-entry))
                 :caller-impact :compatible
                 :implementer-impact :compatible
                 :details (list :interface
                                (interface-info-name new-entry)))
                differences))))
    (nreverse (remove-duplicates differences :test #'equal))))

(defun load-interface-for-comparison (root module search-roots)
  (handler-case
      (multiple-value-bind (config effective-module effective-roots diagnostic)
          (resolve-project-check-arguments root module search-roots)
        (if diagnostic
            (values nil nil diagnostic)
            (multiple-value-bind (checked interface)
                (check-project-internal
                 (project-config-root config) effective-module effective-roots)
              (if (diagnostic-p checked)
                  (values nil nil checked)
                  (values checked interface nil)))))
    (castam-elaboration-error (condition)
      (values nil nil (castam-elaboration-error-diagnostic condition)))
    (erasure-error (condition)
      (values nil nil (erasure-error->diagnostic condition)))
    (runtime-error (condition)
      (values nil nil (runtime-error->diagnostic condition)))
    (lexer-error (condition)
      (values nil nil (lexer-error->diagnostic condition)))
    (parser-error (condition)
      (values nil nil (parser-error->diagnostic condition)))
    (core-type-error (condition)
      (values nil nil (core-type-error->diagnostic condition)))
    (core-definition-error (condition)
      (values nil nil (core-definition-error->diagnostic condition)))
    (core-eval-error (condition)
      (values nil nil (core-eval-error->diagnostic condition)))
    (core-syntax-error (condition)
      (values nil nil (core-syntax-error->diagnostic condition)))))

(defun compare-project-interfaces (old-root new-root &key (module "main")
                                                      search-roots)
  (multiple-value-bind (old-checked old-interface old-diagnostic)
      (load-interface-for-comparison old-root module search-roots)
    (when old-diagnostic
      (return-from compare-project-interfaces
        (list (make-interface-difference
               :code :old-check-failed
               :message (format nil "old project failed to check: ~A"
                                (diagnostic-code old-diagnostic))
               :caller-impact :breaking
               :implementer-impact :breaking
               :details old-diagnostic))))
    (multiple-value-bind (new-checked new-interface new-diagnostic)
        (load-interface-for-comparison new-root module search-roots)
      (when new-diagnostic
        (return-from compare-project-interfaces
          (list (make-interface-difference
                 :code :new-check-failed
                 :message (format nil "new project failed to check: ~A"
                                  (diagnostic-code new-diagnostic))
                 :caller-impact :breaking
                 :implementer-impact :breaking
                 :details new-diagnostic))))
      (if (or (null old-interface) (null new-interface))
          (list (make-interface-difference
                 :code :module-interface-missing
                 :message "module interface could not be compared"
                 :caller-impact :breaking
                 :implementer-impact :breaking))
          (compare-module-interfaces-internal
           old-checked old-interface new-checked new-interface)))))
