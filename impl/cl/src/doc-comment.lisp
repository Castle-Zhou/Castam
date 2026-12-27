(in-package #:castam)

(defparameter *doc-comment-known-tags*
  '("description"
    "param"
    "returns"
    "example"
    "file"
    "module"
    "author"
    "since"
    "deprecated"
    "see"
    "note"
    "warning"
    "todo"
    "requires"
    "time-complexity"
    "space-complexity"))

(defstruct doc-param
  name
  index
  display-name
  text)

(defstruct parsed-doc-comment
  raw
  has-tags-p
  summary
  description
  params
  returns
  examples
  file
  module
  author
  since
  deprecated
  sees
  notes
  warnings
  todos
  requires
  time-complexity
  space-complexity)

(defun doc-split-lines (text)
  (let ((lines nil)
        (start 0)
        (index 0)
        (len (length text)))
    (loop while (< index len)
          do (let ((ch (char text index)))
               (cond
                 ((char= ch #\NewLine)
                  (push (subseq text start index) lines)
                  (incf index)
                  (setf start index))
                 ((char= ch #\Return)
                  (push (subseq text start index) lines)
                  (incf index)
                  (when (and (< index len)
                             (char= (char text index) #\NewLine))
                    (incf index))
                  (setf start index))
                 (t (incf index)))))
    (push (subseq text start len) lines)
    (nreverse lines)))

(defun doc-trim-blank-lines (lines)
  (let ((start 0)
        (end (length lines)))
    (loop while (and (< start end)
                     (zerop (length (string-trim '(#\Space #\Tab)
                                                 (nth start lines)))))
          do (incf start))
    (loop while (and (< start end)
                     (zerop (length (string-trim '(#\Space #\Tab)
                                                 (nth (1- end) lines)))))
          do (decf end))
    (if (>= start end)
        nil
        (subseq lines start end))))

(defun doc-join-lines (lines)
  (let ((trimmed (doc-trim-blank-lines lines)))
    (if trimmed
        (format nil "~{~A~^~%~}" trimmed)
        "")))

(defun doc-parse-tag-header (line)
  "If LINE begins with a recognized @tag, return (values tag-name rest-of-line)."
  (let ((trimmed (string-left-trim '(#\Space #\Tab) line)))
    (when (and (> (length trimmed) 1)
               (char= (char trimmed 0) #\@))
      (let* ((len (length trimmed))
             (end 1))
        (loop while (and (< end len)
                         (let ((ch (char trimmed end)))
                           (or (alphanumericp ch) (char= ch #\-))))
              do (incf end))
        (let ((tag (subseq trimmed 1 end)))
          (when (and (member tag *doc-comment-known-tags* :test #'string=)
                     (or (= end len)
                         (member (char trimmed end) '(#\Space #\Tab))))
            (values tag
                    (string-trim '(#\Space #\Tab)
                                 (subseq trimmed end)))))))))

(defun doc-parse-param-value (text)
  "Parse '@param' body into a DOC-PARAM supporting 'name desc', '0 desc', and '0(name) desc'."
  (let* ((trimmed (string-left-trim '(#\Space #\Tab) text))
         (len (length trimmed)))
    (when (plusp len)
      (let ((token-end 0))
        (loop while (and (< token-end len)
                         (not (member (char trimmed token-end)
                                      '(#\Space #\Tab #\NewLine #\Return))))
              do (incf token-end))
        (let* ((head (subseq trimmed 0 token-end))
               (rest (string-trim '(#\Space #\Tab #\NewLine #\Return)
                                  (subseq trimmed token-end)))
               (paren-pos (position #\( head))
               (close-pos (position #\) head)))
          (cond
            ;; 0(world)
            ((and paren-pos close-pos
                  (= close-pos (1- (length head)))
                  (> paren-pos 0)
                  (> close-pos (1+ paren-pos))
                  (every #'digit-char-p (subseq head 0 paren-pos)))
             (let ((index (parse-integer (subseq head 0 paren-pos)))
                   (display-name (subseq head (1+ paren-pos) close-pos)))
               (make-doc-param
                :name nil
                :index index
                :display-name display-name
                :text rest)))
            ;; 0
            ((every #'digit-char-p head)
             (make-doc-param
              :name nil
              :index (parse-integer head)
              :display-name nil
              :text rest))
            ;; named parameter
            (t
             (make-doc-param
              :name head
              :index nil
              :display-name head
              :text rest))))))))

(defun parse-doc-comment (text)
  (when (and (stringp text) (plusp (length text)))
    (let ((result (make-parsed-doc-comment :raw text))
          (lines (doc-split-lines text))
          (in-fence-p nil)
          (current-tag nil)
          (current-lines nil)
          (summary-lines nil)
          (descriptions nil)
          (params nil)
          (examples nil)
          (sees nil)
          (notes nil)
          (warnings nil)
          (todos nil)
          (requires nil))
      (labels ((flush-current ()
                 (when current-tag
                   (let ((value (doc-join-lines (nreverse current-lines))))
                     (cond
                       ((string= current-tag "description")
                        (when (plusp (length value))
                          (push value descriptions)))
                       ((string= current-tag "param")
                        (let ((param (doc-parse-param-value value)))
                          (when param
                            (push param params))))
                       ((string= current-tag "returns")
                        (when (plusp (length value))
                          (setf (parsed-doc-comment-returns result) value)))
                       ((string= current-tag "example")
                        (when (plusp (length value))
                          (push value examples)))
                       ((string= current-tag "file")
                        (when (plusp (length value))
                          (setf (parsed-doc-comment-file result) value)))
                       ((string= current-tag "module")
                        (when (plusp (length value))
                          (setf (parsed-doc-comment-module result) value)))
                       ((string= current-tag "author")
                        (when (plusp (length value))
                          (setf (parsed-doc-comment-author result) value)))
                       ((string= current-tag "since")
                        (when (plusp (length value))
                          (setf (parsed-doc-comment-since result) value)))
                       ((string= current-tag "deprecated")
                        (setf (parsed-doc-comment-deprecated result) value))
                       ((string= current-tag "see")
                        (when (plusp (length value))
                          (push value sees)))
                       ((string= current-tag "note")
                        (when (plusp (length value))
                          (push value notes)))
                       ((string= current-tag "warning")
                        (when (plusp (length value))
                          (push value warnings)))
                       ((string= current-tag "todo")
                        (when (plusp (length value))
                          (push value todos)))
                       ((string= current-tag "requires")
                        (when (plusp (length value))
                          (push value requires)))
                       ((string= current-tag "time-complexity")
                        (when (plusp (length value))
                          (setf (parsed-doc-comment-time-complexity result)
                                value)))
                       ((string= current-tag "space-complexity")
                        (when (plusp (length value))
                          (setf (parsed-doc-comment-space-complexity result)
                                value)))))
                   (setf current-tag nil
                         current-lines nil))))
        (dolist (line lines)
          (let ((trimmed (string-left-trim '(#\Space #\Tab) line)))
            (when (and (>= (length trimmed) 3)
                       (string= (subseq trimmed 0 3) "```"))
              (setf in-fence-p (not in-fence-p)))
            (if in-fence-p
                (if current-tag
                    (push line current-lines)
                    (push line summary-lines))
                (multiple-value-bind (tag rest)
                    (doc-parse-tag-header line)
                  (if tag
                      (progn
                        (flush-current)
                        (setf (parsed-doc-comment-has-tags-p result) t
                              current-tag tag
                              current-lines (if (plusp (length rest))
                                                (list rest)
                                                nil)))
                      (if current-tag
                          (push line current-lines)
                          (push line summary-lines)))))))
        (flush-current))
      (let ((summary (doc-join-lines (nreverse summary-lines))))
        (when (plusp (length summary))
          (setf (parsed-doc-comment-summary result) summary)))
      (when descriptions
        (setf (parsed-doc-comment-description result)
              (format nil "~{~A~^~%~%~}" (nreverse descriptions))))
      (setf (parsed-doc-comment-params result) (nreverse params)
            (parsed-doc-comment-examples result) (nreverse examples)
            (parsed-doc-comment-sees result) (nreverse sees)
            (parsed-doc-comment-notes result) (nreverse notes)
            (parsed-doc-comment-warnings result) (nreverse warnings)
            (parsed-doc-comment-todos result) (nreverse todos)
            (parsed-doc-comment-requires result) (nreverse requires))
      result)))

(defun doc-comment-deprecated-p (text)
  (let ((parsed (parse-doc-comment text)))
    (and parsed (not (null (parsed-doc-comment-deprecated parsed))))))

(defun doc-comment-summary-text (text)
  (let ((parsed (parse-doc-comment text)))
    (when parsed
      (or (parsed-doc-comment-summary parsed)
          (parsed-doc-comment-file parsed)
          (parsed-doc-comment-description parsed)))))

(defun doc-comment-resolve-param (parsed-doc param-name param-index)
  "Resolve documentation for a parameter at PARAM-INDEX (0-based) with optional PARAM-NAME.
Returns (values doc-text display-name)."
  (when parsed-doc
    (let ((matched
            (or (and (integerp param-index)
                     (find param-index (parsed-doc-comment-params parsed-doc)
                           :key #'doc-param-index
                           :test #'eql))
                (and (stringp param-name)
                     (plusp (length param-name))
                     (find param-name (parsed-doc-comment-params parsed-doc)
                           :key #'doc-param-name
                           :test #'equal)))))
      (when matched
        (values (let ((text (doc-param-text matched)))
                  (and text (plusp (length text)) text))
                (doc-param-display-name matched))))))

(defun doc-render-section-list (title items)
  (when items
    (if (= (length items) 1)
        (format nil "**~A**: ~A" title (first items))
        (format nil "**~A**:~%~{- ~A~^~%~}" title items))))

(defun render-doc-comment-markdown (text)
  (when (and (stringp text) (plusp (length text)))
    (let ((parsed (parse-doc-comment text)))
      (if (or (null parsed)
              (not (parsed-doc-comment-has-tags-p parsed)))
          text
          (let ((sections nil))
            (when (not (null (parsed-doc-comment-deprecated parsed)))
              (let ((reason (parsed-doc-comment-deprecated parsed)))
                (push (if (plusp (length reason))
                          (format nil "> **Deprecated**: ~A" reason)
                          "> **Deprecated**")
                      sections)))
            (when (parsed-doc-comment-file parsed)
              (push (format nil "**~A**" (parsed-doc-comment-file parsed))
                    sections))
            (when (parsed-doc-comment-summary parsed)
              (push (parsed-doc-comment-summary parsed) sections))
            (when (parsed-doc-comment-description parsed)
              (push (parsed-doc-comment-description parsed) sections))
            (when (parsed-doc-comment-params parsed)
              (let ((param-lines
                      (mapcar
                       (lambda (param)
                         (let ((label
                                 (cond
                                   ((doc-param-name param)
                                    (format nil "`~A`" (doc-param-name param)))
                                   ((doc-param-display-name param)
                                    (format nil "`~A`"
                                            (doc-param-display-name param)))
                                   ((integerp (doc-param-index param))
                                    (format nil "`#~D`"
                                            (doc-param-index param)))
                                   (t "`?`")))
                               (desc (doc-param-text param)))
                           (if (and desc (plusp (length desc)))
                               (format nil "- ~A — ~A" label desc)
                               (format nil "- ~A" label))))
                       (parsed-doc-comment-params parsed))))
                (push (format nil "**Parameters**~%~{~A~^~%~}" param-lines)
                      sections)))
            (when (parsed-doc-comment-returns parsed)
              (push (format nil "**Returns**: ~A"
                            (parsed-doc-comment-returns parsed))
                    sections))
            (when (parsed-doc-comment-requires parsed)
              (push (doc-render-section-list
                     "Requires" (parsed-doc-comment-requires parsed))
                    sections))
            (let ((complexity-lines nil))
              (when (parsed-doc-comment-time-complexity parsed)
                (push (format nil "**Time Complexity**: ~A"
                              (parsed-doc-comment-time-complexity parsed))
                      complexity-lines))
              (when (parsed-doc-comment-space-complexity parsed)
                (push (format nil "**Space Complexity**: ~A"
                              (parsed-doc-comment-space-complexity parsed))
                      complexity-lines))
              (when complexity-lines
                (push (format nil "~{~A~^~%~}" (nreverse complexity-lines))
                      sections)))
            (dolist (example (parsed-doc-comment-examples parsed))
              (if (search "```" example)
                  (push (format nil "**Example**~%~A" example) sections)
                  (push (format nil "**Example**~%```castam~%~A~%```" example)
                        sections)))
            (when (parsed-doc-comment-notes parsed)
              (push (doc-render-section-list
                     "Note" (parsed-doc-comment-notes parsed))
                    sections))
            (when (parsed-doc-comment-warnings parsed)
              (push (doc-render-section-list
                     "Warning" (parsed-doc-comment-warnings parsed))
                    sections))
            (when (parsed-doc-comment-sees parsed)
              (push (doc-render-section-list
                     "See" (parsed-doc-comment-sees parsed))
                    sections))
            (when (parsed-doc-comment-todos parsed)
              (push (doc-render-section-list
                     "Todo" (parsed-doc-comment-todos parsed))
                    sections))
            (let ((meta nil))
              (when (parsed-doc-comment-module parsed)
                (push (format nil "Module: `~A`"
                              (parsed-doc-comment-module parsed))
                      meta))
              (when (parsed-doc-comment-author parsed)
                (push (format nil "Author: ~A"
                              (parsed-doc-comment-author parsed))
                      meta))
              (when (parsed-doc-comment-since parsed)
                (push (format nil "Since: ~A"
                              (parsed-doc-comment-since parsed))
                      meta))
              (when meta
                (push (format nil "~{~A~^ · ~}" (nreverse meta)) sections)))
            (if sections
                (format nil "~{~A~^~%~%~}" (nreverse sections))
                text))))))
