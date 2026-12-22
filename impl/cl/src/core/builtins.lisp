(in-package #:castam)

(defparameter *builtin-numeric-types*
  (list
   (list :id "std:Int"
         :name "Int"
         :suffix "Int"
         :kind :integer
         :bits nil
         :signed t
         :unrestricted-p t
         :runtime-representation :value
         :ffi-descriptor nil)
   (list :id "std:Float"
         :name "Float"
         :suffix "Float"
         :kind :float
         :bits 64
         :signed nil
         :unrestricted-p t
         :runtime-representation :value
         :from-int-op "std:floatFromInt"
         :ffi-descriptor "f64")
   (list :id "std:Float32"
         :name "Float32"
         :suffix "Float32"
         :kind :float
         :bits 32
         :signed nil
         :unrestricted-p t
         :runtime-representation :value
         :from-int-op "std:float32FromInt"
         :ffi-descriptor "f32")
   (list :id "std:Int8"
         :name "Int8"
         :suffix "Int8"
         :kind :integer
         :bits 8
         :signed t
         :unrestricted-p t
         :runtime-representation :value
         :ffi-descriptor "i8")
   (list :id "std:Int16"
         :name "Int16"
         :suffix "Int16"
         :kind :integer
         :bits 16
         :signed t
         :unrestricted-p t
         :runtime-representation :value
         :ffi-descriptor "i16")
   (list :id "std:Int32"
         :name "Int32"
         :suffix "Int32"
         :kind :integer
         :bits 32
         :signed t
         :unrestricted-p t
         :runtime-representation :value
         :ffi-descriptor "i32")
   (list :id "std:Int64"
         :name "Int64"
         :suffix "Int64"
         :kind :integer
         :bits 64
         :signed t
         :unrestricted-p t
         :runtime-representation :value
         :ffi-descriptor "i64")
   (list :id "std:UInt8"
         :name "UInt8"
         :suffix "UInt8"
         :kind :integer
         :bits 8
         :signed nil
         :unrestricted-p t
         :runtime-representation :value
         :ffi-descriptor "u8")
   (list :id "std:UInt16"
         :name "UInt16"
         :suffix "UInt16"
         :kind :integer
         :bits 16
         :signed nil
         :unrestricted-p t
         :runtime-representation :value
         :ffi-descriptor "u16")
   (list :id "std:UInt32"
         :name "UInt32"
         :suffix "UInt32"
         :kind :integer
         :bits 32
         :signed nil
         :unrestricted-p t
         :runtime-representation :value
         :ffi-descriptor "u32")
   (list :id "std:UInt64"
         :name "UInt64"
         :suffix "UInt64"
         :kind :integer
         :bits 64
         :signed nil
         :unrestricted-p t
         :runtime-representation :value
         :ffi-descriptor "u64")))

(defparameter *builtin-type-aliases*
  '(("Float64" . "std:Float")))

(defparameter *builtin-extra-operator-descriptors*
  (list
   (list :id "std:eqBool" :name "eqBool" :op :eq-bool :arity 2
         :arg-types (list *bool-type-id* *bool-type-id*)
         :result-type *bool-type-id*)
   (list :id "std:showBool" :name "showBool" :op :show-bool :arity 1
         :arg-types (list *bool-type-id*)
         :result-type "std:String")
   (list :id "std:eqString" :name "eqString" :op :eq-string :arity 2
         :arg-types (list "std:String" "std:String")
         :result-type *bool-type-id*)
   (list :id "std:ltString" :name "ltString" :op :lt-string :arity 2
         :arg-types (list "std:String" "std:String")
         :result-type *bool-type-id*)
   (list :id "std:concatString" :name "concatString" :op :concat-string :arity 2
         :arg-types (list "std:String" "std:String")
         :result-type "std:String")
   (list :id "std:formatFloatFixed" :name "formatFloatFixed"
         :op :format-float-fixed :arity 2
         :arg-types (list "std:Float" "std:Nat")
         :result-type "std:String")
   (list :id "std:eqChar" :name "eqChar" :op :eq-char :arity 2
         :arg-types (list "std:Char" "std:Char")
         :result-type *bool-type-id*)
   (list :id "std:ltChar" :name "ltChar" :op :lt-char :arity 2
         :arg-types (list "std:Char" "std:Char")
         :result-type *bool-type-id*)
   (list :id "std:showChar" :name "showChar" :op :show-char :arity 1
         :arg-types (list "std:Char")
         :result-type "std:String")))

(defun builtin-numeric-type-descriptors ()
  *builtin-numeric-types*)

(defun builtin-numeric-type-descriptor-by-id (id)
  (find id *builtin-numeric-types*
        :key (lambda (descriptor) (getf descriptor :id))
        :test #'string=))

(defun builtin-numeric-type-descriptor-by-name (name)
  (let ((id (cdr (assoc name (builtin-type-name-alist) :test #'string=))))
    (and id (builtin-numeric-type-descriptor-by-id id))))

(defun builtin-type-name-alist ()
  (append
   (loop for descriptor in *builtin-numeric-types*
         collect (cons (getf descriptor :name) (getf descriptor :id)))
   *builtin-type-aliases*))

(defun builtin-reserved-numeric-names ()
  (mapcar #'car (builtin-type-name-alist)))

(defun builtin-literal-type-id (kind)
  (cdr (assoc kind
              '((:integer . "std:Int")
                (:float . "std:Float")
                (:string . "std:String")
                (:character . "std:Char"))
              :test #'eq)))

(defun builtin-type-term (type-spec)
  (cond
    ((stringp type-spec)
     (make-core-global :id type-spec))
    ((and (consp type-spec) (eq (first type-spec) :maybe))
     (make-core-app-group
      :function (make-core-global :id "std:Maybe")
      :arguments (list (make-core-global :id (second type-spec)))))
    (t
     (error "unsupported builtin type specification ~S" type-spec))))

(defun builtin-fixed-integer-range (bits signed)
  (if signed
      (values (- (ash 1 (1- bits)))
              (1- (ash 1 (1- bits))))
      (values 0
              (1- (ash 1 bits)))))

(defun builtin-fixed-integer-wrap (value bits signed)
  (let* ((modulus (ash 1 bits))
         (unsigned (mod value modulus)))
    (if (and signed (>= unsigned (ash 1 (1- bits))))
        (- unsigned modulus)
        unsigned)))

(defun builtin-numeric-standard-operator-descriptors (descriptor)
  (let* ((type-id (getf descriptor :id))
         (suffix (getf descriptor :suffix)))
    (append
     (list
      (list :id (format nil "std:eq~A" suffix)
            :name (format nil "eq~A" suffix)
            :op :eq :arity 2 :type-id type-id
            :arg-types (list type-id type-id)
            :result-type *bool-type-id*)
      (list :id (format nil "std:lt~A" suffix)
            :name (format nil "lt~A" suffix)
            :op :lt :arity 2 :type-id type-id
            :arg-types (list type-id type-id)
            :result-type *bool-type-id*)
      (list :id (format nil "std:add~A" suffix)
            :name (format nil "add~A" suffix)
            :op :add :arity 2 :type-id type-id
            :arg-types (list type-id type-id)
            :result-type type-id)
      (list :id (format nil "std:mul~A" suffix)
            :name (format nil "mul~A" suffix)
            :op :mul :arity 2 :type-id type-id
            :arg-types (list type-id type-id)
            :result-type type-id)
      (list :id (format nil "std:neg~A" suffix)
            :name (format nil "neg~A" suffix)
            :op :neg :arity 1 :type-id type-id
            :arg-types (list type-id)
            :result-type type-id)
      (list :id (format nil "std:div~A" suffix)
            :name (format nil "div~A" suffix)
            :op :div :arity 2 :type-id type-id
            :arg-types (list type-id type-id)
            :result-type type-id)
      (list :id (format nil "std:show~A" suffix)
            :name (format nil "show~A" suffix)
            :op :show :arity 1 :type-id type-id
            :arg-types (list type-id)
            :result-type "std:String"))
     (when (eq (getf descriptor :kind) :integer)
       (list
        (list :id (format nil "std:mod~A" suffix)
              :name (format nil "mod~A" suffix)
              :op :mod :arity 2 :type-id type-id
              :arg-types (list type-id type-id)
              :result-type type-id))))))

(defun builtin-numeric-conversion-descriptors ()
  (append
   (list
    (list :id "std:floatFromInt"
          :name "floatFromInt"
          :op :int-to-float
          :arity 1
          :type-id "std:Float"
          :arg-types (list "std:Int")
          :result-type "std:Float")
    (list :id "std:float32FromInt"
          :name "float32FromInt"
          :op :int-to-float
          :arity 1
          :type-id "std:Float32"
          :arg-types (list "std:Int")
          :result-type "std:Float32")
    (list :id "std:float32ToFloat"
          :name "float32ToFloat"
          :op :float-to-float
          :arity 1
          :type-id "std:Float"
          :arg-types (list "std:Float32")
          :result-type "std:Float")
    (list :id "std:floatToFloat32"
          :name "floatToFloat32"
          :op :float-to-float
          :arity 1
          :type-id "std:Float32"
          :arg-types (list "std:Float")
          :result-type "std:Float32"))
   (loop for descriptor in *builtin-numeric-types*
         when (and (eq (getf descriptor :kind) :integer)
                   (getf descriptor :bits))
         append
         (let ((id (getf descriptor :id))
               (name (getf descriptor :name))
               (lower (string-downcase (getf descriptor :name))))
           (list
            (list :id (format nil "std:~AToInt" lower)
                  :name (format nil "~AToInt" lower)
                  :op :fixed-to-int
                  :arity 1
                  :type-id id
                  :arg-types (list id)
                  :result-type "std:Int")
            (list :id (format nil "std:intTo~A" name)
                  :name (format nil "intTo~A" name)
                  :op :int-to-fixed
                  :arity 1
                  :type-id id
                  :arg-types (list "std:Int")
                  :result-type id))))))

(defun builtin-core-operator-descriptors ()
  (append
   (loop for descriptor in *builtin-numeric-types*
         append (builtin-numeric-standard-operator-descriptors descriptor))
   (builtin-numeric-conversion-descriptors)))

(defun builtin-operator-descriptors ()
  (append
   (builtin-core-operator-descriptors)
   *builtin-extra-operator-descriptors*))

(defun builtin-operator-name-alist ()
  (mapcar (lambda (descriptor)
            (cons (getf descriptor :name) (getf descriptor :id)))
          (builtin-core-operator-descriptors)))

(defun builtin-type-zero-term ()
  (make-core-universe :level (make-core-global :id "std:Z")))

(defun builtin-numeric-type-definition (descriptor)
  (make-core-definition
   :id (getf descriptor :id)
   :kind :oracle
   :signature (builtin-type-zero-term)
   :body nil
   :total-p t
   :pure-p t
   :unrestricted-p (getf descriptor :unrestricted-p)
   :runtime-representation (getf descriptor :runtime-representation)))

(defun builtin-operator-definition (descriptor)
  (let* ((arg-types (getf descriptor :arg-types))
         (binders
           (loop for type-id in arg-types
                 for index from 0
                 collect (make-core-binder
                          :name (if (= index 0) "x" "y")
                          :type (builtin-type-term type-id)
                          :multiplicity :default
                          :visibility :explicit
                          :relevance :runtime)))
         (signature
           (make-core-pi-group
            :binders binders
            :result (builtin-type-term (getf descriptor :result-type))
            :total-p nil)))
    (make-core-definition
     :id (getf descriptor :id)
     :kind :oracle
     :signature signature
     :body nil
     :total-p t
     :pure-p t)))

(defun builtin-equal-type-definition ()
  (let ((type-term (builtin-type-zero-term)))
    (make-core-definition
     :id *equal-type-id*
     :kind :oracle
     :signature
     (make-core-pi-group
      :binders (list (make-core-binder
                      :name "A"
                      :type (builtin-type-zero-term)
                      :multiplicity :default
                      :visibility :implicit
                      :relevance :erased))
      :result
      (make-core-pi-group
       :binders (list (make-core-binder
                       :name "x"
                       :type (make-core-var :index 0)
                       :multiplicity :default
                       :visibility :explicit
                       :relevance :runtime)
                      (make-core-binder
                       :name "y"
                       :type (make-core-var :index 1)
                       :multiplicity :default
                       :visibility :explicit
                       :relevance :runtime))
       :result type-term
       :total-p nil)
      :total-p nil)
     :body nil
     :total-p t
     :pure-p t)))

(defun builtin-core-definitions ()
  (append
   (list (builtin-equal-type-definition))
   (mapcar #'builtin-numeric-type-definition *builtin-numeric-types*)
   (mapcar #'builtin-operator-definition (builtin-core-operator-descriptors))))
