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

(defparameter *builtin-bitwise-ops*
  '(:bit-and :bit-or :bit-xor :bit-not
    :shl :shr :sar :rotl :rotr
    :popcount :clz :ctz))

;; Signatures for these seven native prelude operators live solely in
;; stdlib/prelude.ctm oracle declarations; only the runtime dispatch tag is
;; recorded here.
(defparameter *builtin-extra-operator-descriptors*
  (list
   (list :id "std:eqString" :op :eq-string)
   (list :id "std:ltString" :op :lt-string)
   (list :id "std:concatString" :op :concat-string)
   (list :id "std:formatFloatFixed" :op :format-float-fixed)
   (list :id "std:eqChar" :op :eq-char)
   (list :id "std:ltChar" :op :lt-char)
   (list :id "std:showChar" :op :show-char)))

(defun builtin-numeric-type-descriptor-by-id (id)
  (find id *builtin-numeric-types*
        :key (lambda (descriptor) (getf descriptor :id))
        :test #'string=))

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
            :op :eq :type-id type-id
            :arg-types (list type-id type-id)
            :result-type *bool-type-id*)
      (list :id (format nil "std:lt~A" suffix)
            :name (format nil "lt~A" suffix)
            :op :lt :type-id type-id
            :arg-types (list type-id type-id)
            :result-type *bool-type-id*)
      (list :id (format nil "std:add~A" suffix)
            :name (format nil "add~A" suffix)
            :op :add :type-id type-id
            :arg-types (list type-id type-id)
            :result-type type-id)
      (list :id (format nil "std:mul~A" suffix)
            :name (format nil "mul~A" suffix)
            :op :mul :type-id type-id
            :arg-types (list type-id type-id)
            :result-type type-id)
      (list :id (format nil "std:neg~A" suffix)
            :name (format nil "neg~A" suffix)
            :op :neg :type-id type-id
            :arg-types (list type-id)
            :result-type type-id)
      (list :id (format nil "std:div~A" suffix)
            :name (format nil "div~A" suffix)
            :op :div :type-id type-id
            :arg-types (list type-id type-id)
            :result-type type-id)
      (list :id (format nil "std:show~A" suffix)
            :name (format nil "show~A" suffix)
            :op :show :type-id type-id
            :arg-types (list type-id)
            :result-type "std:String"))
     (when (eq (getf descriptor :kind) :integer)
       (list
        (list :id (format nil "std:mod~A" suffix)
              :name (format nil "mod~A" suffix)
              :op :mod :type-id type-id
              :arg-types (list type-id type-id)
              :result-type type-id))))))

(defun builtin-numeric-conversion-descriptors ()
  (append
   (list
    (list :id "std:floatFromInt"
          :name "floatFromInt"
          :op :int-to-float
          :type-id "std:Float"
          :arg-types (list "std:Int")
          :result-type "std:Float")
    (list :id "std:float32FromInt"
          :name "float32FromInt"
          :op :int-to-float
          :type-id "std:Float32"
          :arg-types (list "std:Int")
          :result-type "std:Float32")
    (list :id "std:float32ToFloat"
          :name "float32ToFloat"
          :op :float-to-float
          :type-id "std:Float"
          :arg-types (list "std:Float32")
          :result-type "std:Float")
    (list :id "std:floatToFloat32"
          :name "floatToFloat32"
          :op :float-to-float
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
                          :type-id id
                  :arg-types (list id)
                  :result-type "std:Int")
            (list :id (format nil "std:intTo~A" name)
                  :name (format nil "intTo~A" name)
                  :op :int-to-fixed
                          :type-id id
                  :arg-types (list "std:Int")
                  :result-type id))))))

(defun builtin-numeric-bitwise-operator-descriptors (descriptor)
  (when (and (eq (getf descriptor :kind) :integer)
             (getf descriptor :bits))
    (let* ((type-id (getf descriptor :id))
           (suffix (getf descriptor :suffix))
           (signed (getf descriptor :signed))
           (u32-id "std:UInt32"))
      (append
       (list
        (list :id (format nil "std:bitAnd~A" suffix)
              :name (format nil "bitAnd~A" suffix)
              :op :bit-and :type-id type-id
              :arg-types (list type-id type-id)
              :result-type type-id)
        (list :id (format nil "std:bitOr~A" suffix)
              :name (format nil "bitOr~A" suffix)
              :op :bit-or :type-id type-id
              :arg-types (list type-id type-id)
              :result-type type-id)
        (list :id (format nil "std:bitXor~A" suffix)
              :name (format nil "bitXor~A" suffix)
              :op :bit-xor :type-id type-id
              :arg-types (list type-id type-id)
              :result-type type-id)
        (list :id (format nil "std:bitNot~A" suffix)
              :name (format nil "bitNot~A" suffix)
              :op :bit-not :type-id type-id
              :arg-types (list type-id)
              :result-type type-id)
        (list :id (format nil "std:shl~A" suffix)
              :name (format nil "shl~A" suffix)
              :op :shl :type-id type-id
              :arg-types (list type-id u32-id)
              :result-type type-id)
        (list :id (format nil "std:shr~A" suffix)
              :name (format nil "shr~A" suffix)
              :op :shr :type-id type-id
              :arg-types (list type-id u32-id)
              :result-type type-id)
        (list :id (format nil "std:rotl~A" suffix)
              :name (format nil "rotl~A" suffix)
              :op :rotl :type-id type-id
              :arg-types (list type-id u32-id)
              :result-type type-id)
        (list :id (format nil "std:rotr~A" suffix)
              :name (format nil "rotr~A" suffix)
              :op :rotr :type-id type-id
              :arg-types (list type-id u32-id)
              :result-type type-id)
        (list :id (format nil "std:popcount~A" suffix)
              :name (format nil "popcount~A" suffix)
              :op :popcount :type-id type-id
              :arg-types (list type-id)
              :result-type u32-id)
        (list :id (format nil "std:clz~A" suffix)
              :name (format nil "clz~A" suffix)
              :op :clz :type-id type-id
              :arg-types (list type-id)
              :result-type u32-id)
        (list :id (format nil "std:ctz~A" suffix)
              :name (format nil "ctz~A" suffix)
              :op :ctz :type-id type-id
              :arg-types (list type-id)
              :result-type u32-id))
       (when signed
         (list
          (list :id (format nil "std:sar~A" suffix)
                :name (format nil "sar~A" suffix)
                :op :sar :type-id type-id
                :arg-types (list type-id u32-id)
                :result-type type-id)))))))

(defun builtin-core-operator-descriptors ()
  (append
   (loop for descriptor in *builtin-numeric-types*
         append (builtin-numeric-standard-operator-descriptors descriptor))
   (loop for descriptor in *builtin-numeric-types*
         append (builtin-numeric-bitwise-operator-descriptors descriptor))
   (builtin-numeric-conversion-descriptors)))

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

(defun builtin-operator-total-p (descriptor)
  (let ((op (getf descriptor :op))
        (type-id (getf descriptor :type-id)))
    (not (and (member op '(:div :mod) :test #'eq)
              type-id
              (let ((type-descriptor
                      (builtin-numeric-type-descriptor-by-id type-id)))
                (and type-descriptor
                     (eq (getf type-descriptor :kind) :integer)))))))

(defun builtin-operator-definition (descriptor)
  (let* ((arg-types (getf descriptor :arg-types))
         (binders
           (loop for type-id in arg-types
                 for index from 0
                 collect (make-core-binder
                          :name (if (= index 0) "x" "y")
                          :type (builtin-type-term type-id)
                          :multiplicity :default
                          :visibility :explicit)))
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
     :total-p (builtin-operator-total-p descriptor)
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
                      :multiplicity :erased
                      :visibility :implicit))
      :result
      (make-core-pi-group
       :binders (list (make-core-binder
                       :name "x"
                       :type (make-core-var :index 0)
                       :multiplicity :default
                       :visibility :explicit)
                      (make-core-binder
                       :name "y"
                       :type (make-core-var :index 1)
                       :multiplicity :default
                       :visibility :explicit))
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
