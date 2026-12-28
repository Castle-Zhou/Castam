(in-package #:castam)

(defstruct lsp-workspace-entry
  name
  id
  kind
  signature
  expansion
  documentation
  path
  span
  name-span
  source
  module-name)

(defstruct lsp-workspace-index
  (by-name (make-hash-table :test #'equal))
  (by-id (make-hash-table :test #'equal))
  (modules (make-hash-table :test #'equal))
  (module-docs (make-hash-table :test #'equal)))

(defun lsp-workspace-register-entry (index entry &key (by-id-p t))
  (push entry (gethash (lsp-workspace-entry-name entry)
                       (lsp-workspace-index-by-name index)))
  (let ((id (lsp-workspace-entry-id entry)))
    (when (and by-id-p (stringp id) (plusp (length id)))
      (push entry (gethash id (lsp-workspace-index-by-id index)))))
  entry)

(defun lsp-workspace-add-module-info (index info)
  (let* ((module-name (workspace-module-info-name info))
         (path (workspace-module-info-path info))
         (source (workspace-module-info-source info))
         (semantic-info (workspace-module-info-semantic-info info))
         (interface (workspace-module-info-interface info)))
    (unless (gethash module-name (lsp-workspace-index-modules index))
      (setf (gethash module-name (lsp-workspace-index-modules index)) info))
    (when (and semantic-info
               (semantic-info-module-documentation semantic-info)
               (plusp (length (semantic-info-module-documentation
                               semantic-info))))
      (setf (gethash module-name (lsp-workspace-index-module-docs index))
            (semantic-info-module-documentation semantic-info)))
    (let ((module-entries nil))
      (when semantic-info
        (dolist (definition (semantic-info-definitions semantic-info))
          (let ((id (semantic-definition-id definition))
                (kind (semantic-definition-kind definition)))
            (unless (and (eq kind :signature) (null id))
              (let* ((definition-path
                       (semantic-definition-path definition))
                     (entry-source
                       (if (and definition-path path
                                (not (string=
                                      (source-path-key definition-path)
                                      (source-path-key path))))
                           nil
                           source))
                     (entry
                       (make-lsp-workspace-entry
                        :name (semantic-definition-name definition)
                        :id id
                        :kind kind
                        :signature
                        (semantic-definition-signature definition)
                        :expansion
                        (semantic-definition-expansion definition)
                        :documentation
                        (semantic-definition-documentation definition)
                        :path definition-path
                        :span (semantic-definition-span definition)
                        :name-span (semantic-definition-name-span definition)
                        :source entry-source
                        :module-name module-name)))
                (push entry module-entries)
                (lsp-workspace-register-entry index entry))))))
      (when interface
        (let ((exports (module-interface-exports interface)))
          (dolist (export-entry exports)
            (let* ((export-name (car export-entry))
                   (id (cdr export-entry))
                   (target
                     (or (find id module-entries
                               :key #'lsp-workspace-entry-id
                               :test #'equal)
                         (first (gethash id
                                         (lsp-workspace-index-by-id
                                          index))))))
              (when (and target
                         (not (string= export-name
                                       (lsp-workspace-entry-name target))))
                (lsp-workspace-register-entry
                 index
                 (make-lsp-workspace-entry
                  :name export-name
                  :id id
                  :kind (lsp-workspace-entry-kind target)
                  :signature (lsp-workspace-entry-signature target)
                  :expansion (lsp-workspace-entry-expansion target)
                  :documentation
                  (lsp-workspace-entry-documentation target)
                  :path (lsp-workspace-entry-path target)
                  :span (lsp-workspace-entry-span target)
                  :name-span (lsp-workspace-entry-name-span target)
                  :source (lsp-workspace-entry-source target)
                  :module-name module-name)
                 :by-id-p nil))
              (when (and target (stringp export-name))
                (let ((qualified
                        (concatenate 'string module-name "." export-name)))
                  (unless (gethash qualified
                                   (lsp-workspace-index-by-name index))
                    (lsp-workspace-register-entry
                     index
                     (make-lsp-workspace-entry
                      :name qualified
                      :id id
                      :kind (lsp-workspace-entry-kind target)
                      :signature (lsp-workspace-entry-signature target)
                      :expansion (lsp-workspace-entry-expansion target)
                      :documentation
                      (lsp-workspace-entry-documentation target)
                      :path (lsp-workspace-entry-path target)
                      :span (lsp-workspace-entry-span target)
                      :source (lsp-workspace-entry-source target)
                      :module-name module-name)
                     :by-id-p nil))))))))))
  index)

(defun lsp-prelude-module-info ()
  (let ((semantic-info (current-prelude-semantic-info)))
    (when semantic-info
      (make-workspace-module-info
       :name "std"
       :path (namestring (prelude-source-pathname))
       :source *prelude-source*
       :semantic-info semantic-info
       :interface nil))))

(defun lsp-workspace-rebuild (analysis-results &key fallback-entries)
  (let ((index (make-lsp-workspace-index))
        (prelude (lsp-prelude-module-info)))
    (dolist (entry fallback-entries)
      (lsp-workspace-register-entry index entry))
    (when prelude
      (lsp-workspace-add-module-info index prelude))
    (dolist (result analysis-results)
      (dolist (info (analysis-result-workspace-modules result))
        (let ((name (workspace-module-info-name info)))
          (when (and (not (string= name "std"))
                     (null (gethash name
                                    (lsp-workspace-index-modules index))))
            (lsp-workspace-add-module-info index info)))))
    index))

(defun lsp-workspace-entries (index name)
  (gethash name (lsp-workspace-index-by-name index)))

(defun lsp-workspace-entries-for-id (index id)
  (gethash id (lsp-workspace-index-by-id index)))

(defun lsp-workspace-all-names (index)
  (let ((names nil))
    (maphash (lambda (name entries)
               (declare (ignore entries))
               (push name names))
             (lsp-workspace-index-by-name index))
    (sort names #'string<)))
