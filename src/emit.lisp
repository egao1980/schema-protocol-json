(in-package #:schema-protocol-json)

(defvar *defs-key* "$defs"
  "Where emit puts shared definitions: \"definitions\" up to draft-07, \"$defs\" after.")

(defvar *def-keys*)
(setf (documentation '*def-keys* 'variable)
      "Class → its key in the definitions, for the EMIT-CLASS under way.")

(defun def-ref (key)
  "\"#/$defs/KEY\" as a URI reference: pointer-escaped, then percent-encoded."
  (format nil "#/~A/~A" *defs-key* (quri:url-encode (escape-pointer-token key))))


(defun %js (&rest plist)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on plist by #'cddr
          when v
            do (setf (gethash (if (stringp k) k (string-downcase (symbol-name k))) ht) v))
    ht))

(defun %set (table key value)
  (when value
    (setf (gethash key table) value))
  table)

(defvar *exclusive-flags* nil
  "True for draft-04: exclusiveMinimum is a flag beside minimum, not a number.")

(defun %set-bound (table key exclusive-key type-bound slot-bound tighter-p)
  "Write the tighter of TYPE-BOUND (NIL, *, N or (N) for exclusive) and SLOT-BOUND
(inclusive, or NIL) to TABLE (#43). TIGHTER-P: #'> for a minimum, #'< for a maximum."
  (let* ((exclusive (consp type-bound))
         (number (cond (exclusive (first type-bound))
                       ((eq type-bound '*) nil)
                       (t type-bound))))
    (when (and slot-bound (or (null number) (funcall tighter-p slot-bound number)))
      (setf number slot-bound
            exclusive nil))
    (when number
      (when (typep number 'ratio)       ; JSON has none
        (setf number (float number 1d0)))
      (cond ((not exclusive) (setf (gethash key table) number))
            (*exclusive-flags* (setf (gethash key table) number
                                     (gethash exclusive-key table) t))
            (t (setf (gethash exclusive-key table) number))))
    table))

(defun type-json-schema (spec slot defs &key (lengths t))
  "JSON Schema for type SPEC of SLOT. LENGTHS NIL drops the slot's
   :min-length / :max-length: they bound the container only
   (schema-protocol 0.2.3), never its items."
  (let ((kind (type-kind spec)))
    (ecase kind
      (:any (make-hash-table :test #'equal))
      (:null (%js "type" "null"))
      (:string
       (let ((ht (%js "type" "string")))
         (%set ht "minLength" (and lengths slot (slot-min-length slot)))
         (%set ht "maxLength" (and lengths slot (slot-max-length slot)))
         (let ((source (and slot (slot-pattern slot)
                            (gethash (slot-pattern slot) *pattern-sources*))))
           (%set ht "pattern" source))
         (when (and slot (slot-format slot))
           (setf (gethash "format" ht)
                 (string-downcase (symbol-name (slot-format slot)))))
         (when (and slot (slot-description slot))
           (setf (gethash "description" ht) (slot-description slot)))
         ht))
      ((:integer :number :real :float)
       (destructuring-bind (&optional low high) (type-args spec)
         (let ((ht (%js "type" (if (eq kind :integer) "integer" "number"))))
           (%set-bound ht "minimum" "exclusiveMinimum" low (and slot (slot-minimum slot)) #'>)
           (%set-bound ht "maximum" "exclusiveMaximum" high (and slot (slot-maximum slot)) #'<)
           ht)))
      (:boolean (%js "type" "boolean"))
      (:keyword (%js "type" "string"))
      (:symbol (%js "type" "string"))
      (:hash-table (%js "type" "object"))
      (:member (%js "enum" (map 'vector #'wire-json (type-args spec))))
      (:enum (%js "enum" (map 'vector #'wire-json (enum-members spec))))
      (:eql (let ((ht (%js)))
              ;; %JS leaves NIL out, and NIL is false here
              (setf (gethash "const" ht) (wire-json (second spec)))
              ht))
      (:satisfies (%js "type" "object"))
      (:lisp (make-hash-table :test #'equal))
      (:or
       (let ((ht (make-hash-table :test #'equal)))
         (setf (gethash "anyOf" ht)
               (map 'vector (lambda (s) (type-json-schema s slot defs :lengths lengths))
                    (type-args spec)))
         ht))
      ((:vector :list :sequence)
       (let ((ht (%js "type" "array"))
             (elt (sequence-element-type spec slot)))
         (%set ht "minItems" (and lengths slot (slot-min-length slot)))
         (%set ht "maxItems" (and lengths slot (slot-max-length slot)))
         (when elt
           (setf (gethash "items" ht)
                 (type-json-schema elt slot defs :lengths nil)))
         ht))
      (:nested
       (%js "$ref" (def-ref (ensure-def spec defs)))))))

(defun emit-tagged (class defs)
  (let* ((tag (schema-tag class))
         (slot (schema-slot class tag))
         (prop (slot-wire-key slot class))
         (mapping (make-hash-table :test #'equal))
         (one-of '()))
    (dolist (v (reverse (schema-variants class)))
      (let ((ref (def-ref (ensure-def (class-name v) defs))))
        (push (%js "$ref" ref) one-of)
        (dolist (tv (variant-tag-values v tag))
          (setf (gethash (stringify-key tv) mapping) ref))))
    (let ((ht (make-hash-table :test #'equal)))
      (setf (gethash "oneOf" ht) (coerce one-of 'vector))
      (let ((disc (make-hash-table :test #'equal)))
        (setf (gethash "propertyName" disc) prop)
        (setf (gethash "mapping" disc) mapping)
        (setf (gethash "discriminator" ht) disc))
      (let ((source (gethash class *class-sources*)))
        ;; the keywords beside oneOf, which the validator checks (#58, #64)
        (when source
          (let ((rest (make-hash-table :test #'equal)))
            (maphash (lambda (k v)
                       (unless (member k '("$schema" "$id" "$defs" "definitions" "title"
                                           "oneOf" "anyOf" "discriminator")
                                       :test #'equal)
                         (setf (gethash k rest) v)))
                     source)
            (maphash (lambda (k v) (setf (gethash k ht) v))
                     (%source-copy rest class defs)))))
      (setf (gethash "title" ht) (string-downcase (symbol-name (class-name class))))
      ht)))

(defun %union-slot-p (slot class)
  "True when compiled CLASS, a variant, has SLOT only from its union: the schema of the
variant says nothing about it (#64)."
  (and (gethash class *class-sources*)
       (notany (lambda (direct)
                 (eq (slot-definition-name direct) (slot-definition-name slot)))
               (class-direct-slots class))))

(defun object-json-schema (class defs)
  (finalize-schema class)
  (when (and (schema-tag class) (schema-variants class))
    (return-from object-json-schema (emit-tagged class defs)))
  (let ((props (make-hash-table :test #'equal))
        (required '()))
    (dolist (slot (schema-slots class))
      (when (and (slot-wire-p slot) (slot-dump-p slot)
                 (not (%union-slot-p slot class)))
        (let ((key (slot-wire-key slot class)))
          (setf (gethash key props)
                (type-json-schema (slot-definition-type slot) slot defs))
          (multiple-value-bind (default present) (slot-json-default slot)
            (when (and present (hash-table-p (gethash key props)))
              (setf (gethash "default" (gethash key props)) default)))
          (when (slot-is-required-p slot)
            (push key required)))))
    (dolist (cname (schema-class-computes class))
      (let ((key (style-key cname (schema-key-style-policy class)))
            (ht (%js "readOnly" t)))
        (setf (gethash key props) ht)))
    (let ((ht (%js "type" "object")))
      (setf (gethash "properties" ht) props)
      (when required
        (setf (gethash "required" ht) (coerce (nreverse required) 'vector)))
      (let ((extra (schema-class-extra class)))
        (when (and (consp extra) (null (rest extra)))
          (setf extra (first extra)))
        (setf (gethash "additionalProperties" ht) (eq extra :allow)))
      (setf (gethash "title" ht) (string-downcase (symbol-name (class-name class))))
      (let ((source (gethash class *class-sources*)))
        (when source
          (merge-source-keywords ht source class defs)))
      ht)))

;;; Compiled classes: write back what the validator checks (#19) ------------------

(defparameter +source-skipped-keywords+
  '("$schema" "$id" "$defs" "definitions" "properties")
  "Class-level source keywords emit does not copy: document framing,
   definitions (emitted from the classes) and properties (merged per slot).")

(defun %source-class (ref class)
  "The class compiled from local definition REF of compiled CLASS, or NIL."
  (let* ((key (and (stringp ref) (%local-def-key ref)))
         (sym (and key (find-symbol (%sanitize key)
                                    (symbol-package (class-name class)))))
         (target (and sym (find-class sym nil))))
    (and (typep target 'schema-class) target)))

(defun %source-ref (ref class defs)
  "Local definition REF of compiled CLASS → ref into the emitted defs."
  (let ((target (%source-class ref class)))
    (if target
        (def-ref (ensure-def (class-name target) defs))
        ref)))

(defun %source-copy (node class defs &optional (mode :schema))
  "Copy of source schema NODE. MODE :schema rewrites local $refs to the
   emitted defs; :map is a name → schema table, :refs a name → $ref one; :data is
   copied as is."
  (cond
    ((hash-table-p node)
     (let ((out (make-hash-table :test #'equal)))
       (maphash
        (lambda (k v)
          (setf (gethash k out)
                (ecase mode
                  (:data (%source-copy v class defs :data))
                  (:map (%source-copy v class defs :schema))
                  (:refs (%source-ref v class defs))
                  (:schema
                   (cond
                     ((and (member k '("$ref" "$dynamicRef") :test #'equal) (stringp v)) (%source-ref v class defs))
                     ;; of a discriminator
                     ((and (equal k "mapping") (hash-table-p v)) (%source-copy v class defs :refs))
                     ((member k '("const" "enum" "default" "examples") :test #'equal)
                      (%source-copy v class defs :data))
                     ((member k '("properties" "patternProperties" "$defs" "definitions"
                                  "dependentSchemas" "dependencies")
                              :test #'equal)
                      (%source-copy v class defs :map))
                     (t (%source-copy v class defs :schema)))))))
        node)
       out))
    ((and (vectorp node) (not (stringp node)))
     (map 'vector (lambda (x) (%source-copy x class defs mode)) node))
    (t node)))

(defun %source-lookup (class)
  "$ref in the source of compiled CLASS → the schema its definition's class was made from."
  (lambda (ref)
    (let ((target (%source-class ref class)))
      (and target (values (gethash target *class-sources*))))))

(defun merge-source-keywords (ht node class defs)
  "Write the keywords of source NODE that compiled CLASS checks through its
   validator back into HT, the schema emitted from the class."
  (let ((props (gethash "properties" ht))
        (source-props (gethash "properties" node)))
    ;; a property the slot type cannot express is copied whole
    (when (and (hash-table-p props) (hash-table-p source-props))
      (maphash (lambda (k v)
                 (when (needs-validator-p v :lookup (%source-lookup class))
                   (setf (gethash (stringify-key k) props)
                         (%source-copy v class defs))))
               source-props))
    ;; a definition with neither type nor properties is a keyword node
    (unless (or (nth-value 1 (gethash "type" node)) (hash-table-p source-props))
      (remhash "type" ht)
      (remhash "properties" ht)
      (remhash "additionalProperties" ht))
    ;; the class's own additionalProperties would leave it nothing to check
    (when (nth-value 1 (gethash "unevaluatedProperties" node))
      (remhash "additionalProperties" ht))
    (let ((rest (make-hash-table :test #'equal)))
      (maphash (lambda (k v)
                 (unless (member k +source-skipped-keywords+ :test #'equal)
                   (setf (gethash k rest) v)))
               node)
      (maphash (lambda (k v) (setf (gethash k ht) v))
               (%source-copy rest class defs)))
    ht))

(defun %free-def-key (class defs)
  "The key for CLASS, new in DEFS: its downcased name; when another class has
that one, PACKAGE.NAME, then PACKAGE.NAME-2 and up (#46)."
  (let* ((symbol (class-name class))
         (name (string-downcase (symbol-name symbol)))
         (package (symbol-package symbol))
         (qualified (format nil "~@[~A.~]~A"
                            (and package (string-downcase (package-name package)))
                            name)))
    (flet ((free-p (key) (not (nth-value 1 (gethash key defs)))))
      (cond ((free-p name) name)
            ((free-p qualified) qualified)
            (t (loop for n from 2
                     for key = (format nil "~A-~D" qualified n)
                     when (free-p key) return key))))))

(defun ensure-def (name defs)
  "The key in DEFS of the class named NAME, emitted there if it is not yet. Two
classes never share a key."
  (let ((class (find-schema name)))
    (or (gethash class *def-keys*)
        (let ((key (%free-def-key class defs)))
          (setf (gethash class *def-keys*) key
                (gethash key defs) (make-hash-table :test #'equal)) ; taken: CLASS may refer to itself
          (setf (gethash key defs) (object-json-schema class defs))
          key))))

(defun emit-class (schema &key (draft :draft-07))
  (let* ((*defs-key* (if (member (canonical-draft draft) '(:draft-04 :draft-06 :draft-07))
                         "definitions"
                         "$defs"))
         (*exclusive-flags* (eq (canonical-draft draft) :draft-04))
         (*def-keys* (make-hash-table :test #'eq))
         (class (schema-of schema))
         (defs (make-hash-table :test #'equal))
         (root (object-json-schema class defs)))
    (setf (gethash "$schema" root) (draft-uri draft))
    (when (plusp (hash-table-count defs))
      (setf (gethash *defs-key* root) defs))
    root))

(defun emit (schema &key (draft :draft-07))
  "SCHEMA-CLASS / name / instance / document → JSON Schema hash-table."
  (cond
    ((json-schema-document-p schema)
     (let ((table (stringify-json (json-schema-table schema))))
       (unless (gethash "$schema" table)
         (setf (gethash "$schema" table)
               (draft-uri (or draft (json-schema-draft schema) :draft-07))))
       table))
    ((hash-table-p schema)
     (stringify-json schema))
    (t (emit-class schema :draft draft))))

(defun slot-json-default (slot)
  "Constant JSON-able initform of SLOT → (values json-value T), else NIL NIL (#13)."
  (let ((initform (closer-mop:slot-definition-initform slot)))
    (if (and (closer-mop:slot-definition-initfunction slot)
             (constantp initform))
        (let ((value (eval initform)))
          (cond
            ((or (stringp value) (realp value) (eq value t) (eq value :null))
             (values value t))
            ((null value)
             (if (eq (type-kind (slot-definition-type slot)) :boolean)
                 (values nil t)
                 (values nil nil)))
            ((keywordp value) (values (string-downcase (symbol-name value)) t))
            (t (values nil nil))))
        (values nil nil))))
