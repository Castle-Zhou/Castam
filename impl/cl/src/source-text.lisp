(in-package #:castam)

;;;; Source spans and position helpers

(defstruct span
  start-line
  start-column
  end-line
  end-column)

(defun pos<= (line1 column1 line2 column2)
  (or (< line1 line2)
      (and (= line1 line2)
           (<= column1 column2))))

(defun pos< (line1 column1 line2 column2)
  (or (< line1 line2)
      (and (= line1 line2)
           (< column1 column2))))

(defun span-equal-p (left right)
  (and left right
       (= (span-start-line left) (span-start-line right))
       (= (span-start-column left) (span-start-column right))
       (= (span-end-line left) (span-end-line right))
       (= (span-end-column left) (span-end-column right))))

(defun span-key (span)
  (when span
    (list (span-start-line span)
          (span-start-column span)
          (span-end-line span)
          (span-end-column span))))

(defun span-contains-point-p (line column span)
  (when span
    (and (pos<= (span-start-line span) (span-start-column span)
                line column)
         (pos<= line column
                (span-end-line span) (span-end-column span)))))

(defun surface-span (node)
  (when node
    (handler-case (slot-value node 'span)
      (error () nil))))

;;;; Text utilities

(defun split-lines (text)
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

(defun collapse-whitespace (text)
  (let ((output (make-string-output-stream))
        (space-p nil))
    (loop for character across text
          do (if (member character '(#\Space #\Tab #\NewLine #\Return))
                 (unless space-p
                   (write-char #\Space output)
                   (setf space-p t))
                 (progn
                   (write-char character output)
                   (setf space-p nil))))
    (string-trim " " (get-output-stream-string output))))

;;;; Project and file utilities

(defun strip-castam-module-extension (name)
  (let ((len (length name)))
    (cond
      ((and (>= len 8) (string= ".ffi.ctm" name :start2 (- len 8)))
       (values (subseq name 0 (- len 8)) :ffi))
      ((and (>= len 6) (string= ".d.ctm" name :start2 (- len 6)))
       (values (subseq name 0 (- len 6)) :declaration))
      ((and (>= len 4) (string= ".ctm" name :start2 (- len 4)))
       (values (subseq name 0 (- len 4)) :source))
      (t (values name nil)))))

(defun find-nearest-project-directory (path)
  (let* ((absolute (uiop:ensure-absolute-pathname (uiop:ensure-pathname path)))
         (current (uiop:ensure-directory-pathname
                   (uiop:pathname-directory-pathname absolute))))
    (loop
      (when (probe-file (merge-pathnames "project.ctm" current))
        (return current))
      (let ((parent (uiop:pathname-parent-directory-pathname current)))
        (when (or (null parent)
                  (string= (namestring parent) (namestring current)))
          (return nil))
        (setf current parent)))))

(defun read-utf8-file-string (path)
  (uiop:read-file-string path :external-format :utf-8))
