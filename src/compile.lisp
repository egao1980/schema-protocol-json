(in-package #:schema-protocol-json)

(defvar *generated-package* (find-package '#:schema-protocol-json.generated))

(defstruct compile-ctx
  (package *generated-package*)
  (owner (gensym "SCHEMA-DOCUMENT"))
  (root-name nil)
  (root-node nil)
  (validator nil)
  (defs (make-hash-table :test #'equal))
  (filled (make-hash-table :test #'eq)))

(defun %sanitize (string)
  (let ((s (substitute #\- #\_ (substitute #\- #\Space (string string)))))
    (if (plusp (length s))
        (string-upcase s)
        "SCHEMA")))

(defun %own-symbol (name string package)
  "The symbol NAME in PACKAGE for STRING, a name in a schema. One of COMMON-LISP would
get a reader or a class of the document: JSON-SCHEMA-ERROR, restart CONTINUE shadows
it in PACKAGE (#66)."
  (let ((symbol (intern name package)))
    (cond
      ((eq (symbol-package symbol) (find-package '#:common-lisp))
       (cerror "Shadow the symbol in the package." 'json-schema-error
               :message (format nil "the name ~S (of a property, a definition or the schema) ~
is the symbol ~A of COMMON-LISP in package ~A; pass as :PACKAGE a package that does not use ~
COMMON-LISP, or none"
                                string name (package-name package)))
       (unintern symbol package)        ; when it is imported
       (shadow name package)
       (values (intern name package)))
      (t symbol))))

(defun %name-symbol (name ctx)
  (let ((package (compile-ctx-package ctx)))
    (etypecase name
      (symbol
       (if (eq (symbol-package name) package)
           name
           (%own-symbol (symbol-name name) (symbol-name name) package)))
      (string (%own-symbol (%sanitize name) name package)))))

(defun %js-get (table key)
  (and (hash-table-p table) (gethash key table)))

(defun register-defs (ctx table)
  (flet ((add (defs)
           (when (hash-table-p defs)
             (maphash (lambda (k v)
                        (setf (gethash k (compile-ctx-defs ctx)) v))
                      defs))))
    (add (%js-get table "$defs"))
    (add (%js-get table "definitions"))))

(defun %local-def-key (ref)
  "\"#/$defs/a%25b\" or \"#/definitions/…\" → decoded definition key, else NIL."
  (multiple-value-bind (base fragment) (uri-split ref)
    (when (and (string= base "") fragment)
      (let ((tokens (handler-case (parse-pointer (fragment-decode fragment))
                      (json-patch:json-pointer-error () nil))))
        (and (= (length tokens) 2)
             (member (first tokens) '("$defs" "definitions") :test #'string=)
             (second tokens))))))

(defun %root-ref-p (ref)
  (and (member ref '("#" "#/") :test #'equal) t))

(defparameter +reference-annotations+
  '("$schema" "$id" "id" "$defs" "definitions" "$comment" "title" "description"
    "default" "examples" "deprecated" "readOnly" "writeOnly" "nullable")
  "Keywords beside a $ref that check nothing.")

(defun %plain-ref (node)
  "The $ref of NODE when NODE checks nothing else, else NIL."
  (let ((ref (%js-get node "$ref")))
    (and (stringp ref)
         (loop for key being the hash-keys of node
               always (or (string= key "$ref")
                          (member key +reference-annotations+ :test #'string=)
                          (uiop:string-prefix-p "x-" key)))
         ref)))

(defun %ref-entry (ref ctx)
  "The definition REF names → (values node key), or NIL: the root, not local, missing."
  (let ((key (and (stringp ref) (%local-def-key ref))))
    (when key
      (multiple-value-bind (node found) (gethash key (compile-ctx-defs ctx))
        (and found (values node key))))))

(defun resolve-ref (ref ctx &optional seen)
  "The class name REF leads to, through definitions that are only a $ref (#57)."
  (let ((key (%local-def-key ref)))
    (cond
      ((%root-ref-p ref)
       (compile-ctx-root-name ctx))
      (key
       (let ((next (%plain-ref (%ref-entry ref ctx))))
         (if (and next
                  (or (%root-ref-p next) (%local-def-key next))
                  (not (member key seen :test #'string=)))
             (resolve-ref next ctx (cons key seen))
             (%name-symbol key ctx))))
      (t (error 'json-schema-ref-error
                :ref ref
                :message "compile maps local #/$defs/… and #/definitions/… refs only")))))

(defun normalize-type-list (typ)
  (cond
    ((null typ) nil)
    ((stringp typ) (list typ))
    ((and (vectorp typ) (not (stringp typ)))
     (map 'list #'identity typ))
    ((listp typ) typ)
    (t (list (princ-to-string typ)))))

(defun extra-policy (node)
  (unless (hash-table-p node)
    (return-from extra-policy :allow))
  (multiple-value-bind (ap present) (gethash "additionalProperties" node)
    (cond
      ((not present) :allow)
      ;; patternProperties allows some of them: the validator tells which (#61)
      ((nth-value 1 (gethash "patternProperties" node)) :allow)
      ((eq ap nil) :forbid)
      ((eq ap t) :allow)
      (t :allow))))

(defun required-set (node)
  (let ((req (%js-get node "required"))
        (out (make-hash-table :test #'equal)))
    (when req
      (map nil (lambda (k) (setf (gethash (stringify-key k) out) t)) req))
    out))

(defvar *class-owners* (make-hash-table :test #'eq)
  "Class name → (document . schema node) COMPILE-SCHEMA made it from (#31).
   The document is its root $id, or a token per COMPILE-SCHEMA call.")

(defun %claim-class (ctx sym node)
  "Record that CTX's document defines SYM from NODE. When another document
   made SYM from a different schema: JSON-SCHEMA-CLASS-CLASH, restart
   CONTINUE redefines it."
  (let ((old (gethash sym *class-owners*))
        (owner (compile-ctx-owner ctx)))
    (when (and old
               (not (equal (car old) owner))
               (not (json-equal (cdr old) node)))
      (cerror "Redefine the class from the new schema." 'json-schema-class-clash :name sym))
    (setf (gethash sym *class-owners*) (cons owner node))))

(defun %ensure-shell (ctx name)
  (let* ((sym (%name-symbol name ctx))
         (class (find-class sym nil)))
    (when (and class (not (eq (class-name class) sym)))
      ;; an earlier document made SYM another name of CLASS
      (setf (find-class sym) nil
            class nil))
    (or class
        (ensure-class sym
                      :metaclass (find-class 'schema-class)
                      :direct-superclasses (list (find-class 'schema-object))
                      :direct-slots '()))))

(defvar *inlining* '()
  "Definitions NODE-TYPE-SPEC is writing inline: one inside itself has no finite type.")

(defun %has-type-p (node type)
  "True when TYPE is among the types NODE names. No type at all is NIL."
  (and (member type (normalize-type-list (%js-get node "type")) :test #'string-equal)
       t))

(defun %literal-spec (node)
  "The slot type of NODE's const or enum, and as second value whether it is all
   there is to check. NIL when no slot type says it: arrays and objects are compared
   by content, a literal may be none of NODE's types (#61). A number is a REAL range
   of one value, as 1 equals 1.0; the validator keeps it a const for EMIT."
  (multiple-value-bind (const const-p) (gethash "const" node)
    (multiple-value-bind (enum enum-p) (gethash "enum" node)
      (let ((literals (if const-p (list const) (coerce enum 'list))))
        (flet ((mapped-p (literal)
                 (and (typep literal '(or string real (member nil t :null)))
                      (or (null (%js-get node "type"))
                          (%has-type-p node (json-type-of literal))
                          (and (realp literal) (%has-type-p node "number"))))))
          (when (and (not (eq const-p enum-p)) (every #'mapped-p literals))
            (let ((numbers (remove-if-not #'realp literals))
                  (names (remove-if #'realp literals)))
              (cond ((null numbers)
                     (values (if const-p `(eql ,const) `(member ,@names)) t))
                    (t (values `(or ,@(and names `((member ,@names)))
                                    ,@(mapcar (lambda (n) `(real ,n ,n)) numbers))
                               nil))))))))))

(defun node-type-spec (node ctx &key name-hint)
  (cond
    ((eq node t) t)
    ((null node) '(member))
    ((not (hash-table-p node))
     (error 'json-schema-error
            :message (format nil "expected schema object, got ~S" (type-of node))))
    (t
     (let ((ref (%js-get node "$ref")))
       (if ref
           (multiple-value-bind (entry key) (%inline-entry ref ctx)
             (cond ((null key) (resolve-ref ref ctx))
                   ;; the validator checks what is below
                   ((member entry *inlining* :test #'eq) t)
                   (t (let ((*inlining* (cons entry *inlining*)))
                        (node-type-spec entry ctx :name-hint key)))))
           (let ((literal (%literal-spec node))
                 ;; oneOf maps to (or …); exactly-one is enforced by the
                 ;; delegated validator (see NEEDS-VALIDATOR-P)
                 (any-of (or (%js-get node "anyOf") (%js-get node "oneOf")))
                 (disc (%js-get node "discriminator"))
                 (types (normalize-type-list (%js-get node "type"))))
             (cond
               (literal literal)
               ((and (hash-table-p disc) any-of)
                (let ((n (%nested-name ctx (or name-hint (gentemp "UNION" (compile-ctx-package ctx)))
                                       node)))
                  (%ensure-shell ctx n)
                  (%fill-class ctx n node)
                  (%name-symbol n ctx)))
               (any-of
                `(or ,@(map 'list (lambda (n) (node-type-spec n ctx :name-hint name-hint))
                            (coerce any-of 'list))))
               ((null types) t)
               ((rest types)
                `(or ,@(mapcar (lambda (ty)
                                 (simple-type-spec ty node ctx :name-hint name-hint))
                               types)))
               (t (simple-type-spec (first types) node ctx :name-hint name-hint)))))))))

(defun simple-type-spec (ty node ctx &key name-hint)
  (let ((ty (string-downcase (string ty))))
    (cond
      ((string= ty "null") :null)
      ((string= ty "string") 'string)
      ((string= ty "boolean") 'boolean)
      ((string= ty "integer")
       (let ((lo (%js-get node "minimum"))
             (hi (%js-get node "maximum")))
         (if (or lo hi)
             `(integer ,(if lo (ceiling lo) '*) ,(if hi (floor hi) '*))
             'integer)))
      ((or (string= ty "number") (string= ty "real"))
       'number)
      ((string= ty "array")
       (let ((items (%js-get node "items")))
         (if (hash-table-p items)
             `(vector ,(node-type-spec items ctx
                                       :name-hint (and name-hint (format nil "~A-item" name-hint))))
             'vector)))
      ((string= ty "object")
       (if (%js-get node "properties")
           (let ((n (%nested-name ctx (or name-hint (gentemp "OBJ" (compile-ctx-package ctx)))
                                  node)))
             (%ensure-shell ctx n)
             (%fill-class ctx n node)
             (%name-symbol n ctx))
           'hash-table))
      (t t))))

(defun %slot-nodes (node ctx)
  "NODE and the definitions its $ref writes inline: a slot has the options of all,
   the first wins."
  (loop with nodes = '()
        for n = node then (values (%inline-entry (%js-get n "$ref") ctx))
        while (and n (not (member n nodes :test #'eq)))
        do (push n nodes)
        finally (return (nreverse nodes))))

(defun %slot-option-p (key node)
  "True when KEY of NODE, a slot's schema, can be an option of the slot. An option
   checks every value it can measure: a length strings, arrays and false (NIL is a
   list), a bound or pattern the items of an array too. So NODE's types must leave
   only what the keyword is about; the validator checks any other (#61)."
  (flet ((types-p (some none)
           (and (some (lambda (type) (%has-type-p node type)) some)
                (notany (lambda (type) (%has-type-p node type)) none))))
    (cond ((member key '("minLength" "maxLength" "pattern") :test #'string=)
           (types-p '("string") '("array" "boolean")))
          ((member key '("minItems" "maxItems") :test #'string=)
           (types-p '("array") '("string" "boolean")))
          ((member key '("minimum" "maximum") :test #'string=)
           (types-p '("integer" "number") '("array"))))))

(defun property-slot (prop-name node ctx required-p)
  (let* ((sym (%name-symbol prop-name ctx))
         (spec (let ((*inlining* '())) ; a new class ends the recursion
                 (node-type-spec node ctx :name-hint (format nil "~A" prop-name))))
         (nodes (%slot-nodes node ctx))
         (slot `(:name ,sym
                 :type ,spec
                 :initargs (,(intern (symbol-name sym) :keyword))
                 :readers (,sym)
                 :writers ((setf ,sym))
                 :key ,(stringify-key prop-name)
                 :required ,required-p
                 :optional ,(not required-p))))
    (labels ((prop (json-key)
               (some (lambda (n) (%js-get n json-key)) nodes))
             (check (json-key)
               ;; of the schema the slot type is from: what is beside a $ref does
               ;; not count before 2019-09, and the validator knows
               (let ((n (first (last nodes))))
                 (and (%slot-option-p json-key n) (%js-get n json-key))))
             (add (v initarg)
               (when v
                 (setf slot (append slot (list initarg v))))))
      (add (check "minLength") :min-length)
      (add (check "maxLength") :max-length)
      (add (check "minItems") :min-length)
      (add (check "maxItems") :max-length)
      (add (check "minimum") :minimum)
      (add (check "maximum") :maximum)
      (add (prop "description") :description)
      (let ((pat (check "pattern")))
        (when (stringp pat)
          (add (pattern-predicate pat) :pattern)))
      (let ((fmt (prop "format")))
        (when (and (stringp fmt)
                   (notany (lambda (n) (%has-type-p n "array")) nodes))
          (add (intern (string-upcase fmt) :keyword) :format)))
      (let ((default (prop "default")))
        (when default
          (setf slot (append slot (list :initform default
                                        :initfunction (constantly default)))))))
    slot))

(defun tagged-node-p (node)
  (and (hash-table-p node)
       (hash-table-p (%js-get node "discriminator"))
       (or (%js-get node "oneOf") (%js-get node "anyOf"))))

(defun %union-requires-p (node)
  "True when NODE, a union, requires a property other than the tag, which every value
of a union has (#58)."
  (let ((tag (%js-get (%js-get node "discriminator") "propertyName")))
    (loop for name being the hash-keys of (required-set node)
            thereis (not (equal name tag)))))

(defun %union-checks-p (node key value)
  "True when the validator checks keyword KEY, with VALUE, of NODE, a union: its slots
are also those of the variants, so they check nothing (#64)."
  (cond ((string= key "properties")
         (let ((tag (%js-get (%js-get node "discriminator") "propertyName")))
           (and (hash-table-p value)
                (loop for name being the hash-keys of value using (hash-value schema)
                        thereis (or (not (equal name tag))
                                    ;; only {"type": "string"}: the variants say it too
                                    (not (hash-table-p schema))
                                    (loop for k being the hash-keys of schema
                                            thereis (not (member k '("type" "title" "description")
                                                                 :test #'equal))))))))
        ((string= key "additionalProperties") (not (eq value t)))
        ((string= key "required") (%union-requires-p node))))

(defun %union-slot (slot)
  "SLOT, from PROPERTY-SLOT, for the class of a union. The variants inherit it, and a
variant parsed on its own takes any value there, or none: a value of the type is read
as that type, and the validator of the union checks the rest (#64)."
  (append (list :type `(or ,(getf slot :type) t) :required nil :optional t)
          (loop for (key value) on slot by #'cddr
                unless (member key '(:type :required :optional :min-length :max-length
                                     :minimum :maximum :pattern :format))
                  append (list key value))))

(defun %closed-to-p (node base)
  "True when NODE, a variant, has additionalProperties false and the union BASE a property
that NODE does not describe: the inherited slot would take it."
  (let ((props (%js-get node "properties"))
        (tag (schema-tag base)))
    (finalize-schema base)
    (and (eq (extra-policy node) :forbid)
         (loop for slot in (schema-slots base)
                 thereis (and (slot-wire-p slot)
                              (not (eq (slot-definition-name slot) tag))
                              ;; a default would be dumped, and refused
                              (not (slot-definition-initfunction slot))
                              (not (and (hash-table-p props)
                                        (nth-value 1 (gethash (slot-wire-key slot base)
                                                              props)))))))))

(defparameter +object-keywords+
  '("properties" "required" "additionalProperties" "patternProperties" "propertyNames"
    "minProperties" "maxProperties" "dependentRequired" "dependentSchemas")
  "Keywords that make a schema without a type one for objects.")

(defun object-schema-p (node lookup &optional seen)
  "True when NODE, a definition, describes objects: a reference to it is its
   class. A reference to any other is the schema written inline (#57). LOOKUP
   maps a $ref to its definition, NIL for one it does not know."
  (flet ((object-p (n) (object-schema-p n lookup (cons node seen))))
    (cond
      ((or (not (hash-table-p node)) (member node seen :test #'eq)) nil)
      ((tagged-node-p node) t)
      ((%js-get node "type")
       (equal (normalize-type-list (%js-get node "type")) '("object")))
      ((loop for key in +object-keywords+
               thereis (nth-value 1 (gethash key node)))
       t)
      ((%js-get node "$ref")
       (let ((target (funcall lookup (%js-get node "$ref"))))
         (or (null target) (object-p target))))
      ((%js-get node "allOf") (some #'object-p (%js-get node "allOf")))
      (t (let ((alternatives (or (%js-get node "anyOf") (%js-get node "oneOf"))))
           (and alternatives (every #'object-p alternatives)))))))

(defun %ref-lookup (ctx)
  (lambda (ref) (values (%ref-entry ref ctx))))

(defun %inline-entry (ref ctx)
  "The definition a REF is written inline for → (values node key), or NIL when
   REF leads to a class."
  (multiple-value-bind (node key) (%ref-entry ref ctx)
    (and key
         (not (object-schema-p node (%ref-lookup ctx)))
         (values node key))))

(defun %def-node (ctx name)
  (let ((sym (%name-symbol name ctx))
        (defs (compile-ctx-defs ctx)))
    (or (gethash (string-downcase (symbol-name sym)) defs)
        (gethash (symbol-name sym) defs)
        (block found
          (maphash (lambda (k v)
                     (when (string-equal k (symbol-name sym))
                       (return-from found v)))
                   defs)
          nil))))

(defun %nested-name (ctx hint node)
  "A name for the class of NODE, an inline schema: HINT, or HINT-2, HINT-3 … when
another schema of the document has it (#52)."
  (loop for n from 1
        for name = (if (= n 1) hint (format nil "~A-~D" hint n))
        for other = (or (gethash (%name-symbol name ctx) (compile-ctx-filled ctx))
                        (%def-node ctx name))
        when (or (null other) (json-equal other node))
          return name))

(defun fill-tagged (ctx name node)
  (let ((sym (%name-symbol name ctx)))
    (when (gethash sym (compile-ctx-filled ctx))
      (return-from fill-tagged (find-class sym)))
    (%claim-class ctx sym node)
    (setf (gethash sym (compile-ctx-filled ctx)) node)
    (let* ((disc (%js-get node "discriminator"))
           (prop (%js-get disc "propertyName"))
           (mapping (%js-get disc "mapping"))
           (one-of (or (%js-get node "oneOf") (%js-get node "anyOf")))
           (tag-sym (%name-symbol (or prop "type") ctx))
           (props (%js-get node "properties"))
           (slots '()))
      (when (hash-table-p props)
        (maphash (lambda (k v)
                   (let ((slot (property-slot k v ctx nil)))
                     (push (if (eq (getf slot :name) tag-sym) slot (%union-slot slot))
                           slots)))
                 props))
      (unless (find tag-sym slots :key (lambda (s) (getf s :name)))
        ;; optional: PARSE as the union looks for the tag itself
        (push `(:name ,tag-sym
                :type t
                :initargs (,(intern (symbol-name tag-sym) :keyword))
                :readers (,tag-sym)
                :writers ((setf ,tag-sym))
                :key ,(stringify-key (or prop "type"))
                :required nil
                :optional t)
              slots))
      (let ((base (ensure-class sym
                                :metaclass (find-class 'schema-class)
                                :direct-superclasses (list (find-class 'schema-object))
                                :direct-slots (nreverse slots)
                                :extra (extra-policy node)
                                :tag tag-sym)))
        (flet ((add-variant (ref vnode)
                 (let ((vsym (etypecase ref
                               (symbol ref)
                               (string (resolve-ref ref ctx)))))
                   (when vnode
                     (%fill-class ctx vsym vnode :supers (list base))))))
          (when (hash-table-p mapping)
            (maphash (lambda (k ref)
                       (declare (ignore k))
                       (when (stringp ref)
                         (add-variant ref (%def-node ctx (resolve-ref ref ctx)))))
                     mapping))
          (when one-of
            (map nil (lambda (item)
                       (cond
                         ((and (hash-table-p item) (%js-get item "$ref"))
                          (let ((ref (%js-get item "$ref")))
                            (add-variant ref (%def-node ctx (resolve-ref ref ctx)))))
                         ((hash-table-p item)
                          (let ((n (or (%js-get item "title")
                                       (gentemp "VAR" (compile-ctx-package ctx)))))
                            (add-variant (%name-symbol n ctx) item)))))
                 (coerce one-of 'list))))
        (find-class sym)))))

(defun %alias-target (ctx node)
  "The class name NODE, only a $ref to an object schema, stands for, else NIL."
  (let ((ref (%plain-ref node)))
    (when (and ref
               (or (%root-ref-p ref) (nth-value 1 (%ref-entry ref ctx)))
               (object-schema-p node (%ref-lookup ctx)))
      (resolve-ref ref ctx))))

(defun %fill-class (ctx name node &key supers)
  (let ((sym (%name-symbol name ctx))
        (target (%alias-target ctx node)))
    (cond
      ;; the root under the name of the definition it refers to: filled as that
      ((and target (eq target sym)) (find-class sym))
      (target
       (setf (gethash sym (compile-ctx-filled ctx)) node)
       (remove-schema sym)
       (setf (find-class sym) (find-class target)))
      (t
       (let ((class (%fill-class-1 ctx name node :supers supers)))
         (when class
           (when (hash-table-p node)
             (setf (gethash class *class-sources*) node))
           (if (and (compile-ctx-validator ctx)
                    (or (needs-validator-p node :lookup (%ref-lookup ctx) :class t)
                        (some (lambda (base) (%closed-to-p node base))
                              (class-direct-superclasses class))))
               (setf (gethash class *class-validators*)
                     (validator-for-node (compile-ctx-validator ctx) node))
               ;; the class may be an earlier definition's, redefined
               (remhash class *class-validators*)))
         class)))))

(defun %fill-class-1 (ctx name node &key supers)
  (when (tagged-node-p node)
    (return-from %fill-class-1 (fill-tagged ctx name node)))
  (let ((sym (%name-symbol name ctx)))
    (when (gethash sym (compile-ctx-filled ctx))
      (return-from %fill-class-1 (find-class sym)))
    (%claim-class ctx sym node)
    (setf (gethash sym (compile-ctx-filled ctx)) node)
    (let* ((props (%js-get node "properties"))
           (req (required-set node))
           (slots '()))
      (when (hash-table-p props)
        (maphash (lambda (k v)
                   (push (property-slot k v ctx (gethash (stringify-key k) req))
                         slots))
                 props))
      (ensure-class sym
                    :metaclass (find-class 'schema-class)
                    :direct-superclasses (or supers (list (find-class 'schema-object)))
                    :direct-slots (nreverse slots)
                    :extra (extra-policy node))
      (find-class sym))))

(defun compile-schema (source &key name (package *generated-package*) draft format)
  "JSON Schema document → schema-class. SOURCE is a table, plist, alist or JSON text.
   NAME defaults to title or a generated symbol.
   Keywords a schema-class cannot express (oneOf exactly-one, not, allOf,
   if/then/else, patternProperties, uniqueItems, multipleOf, …) are checked by
   the JSON Schema validator after parse (VALIDATE-OBJECT :after).
   A class another schema already made under the same name signals
   JSON-SCHEMA-CLASS-CLASH (restart CONTINUE redefines it); pass :PACKAGE
   to keep unrelated documents apart. A name that is a symbol of COMMON-LISP in
   PACKAGE signals JSON-SCHEMA-ERROR (restart CONTINUE shadows it)."
  (let* ((table (table-from-source source :format format))
         (title (%js-get table "title"))
         (id (or (%js-get table "$id") (%js-get table "id")))
         (name (or name
                   (and title (%name-symbol title
                                            (make-compile-ctx :package package)))
                   (gentemp "SCHEMA" package)))
         (ctx (make-compile-ctx :package package
                                :owner (if (stringp id) id (gensym "SCHEMA-DOCUMENT"))
                                :root-name (%name-symbol name (make-compile-ctx :package package))
                                :root-node table)))
    (when (and (stringp source) (null table))
      (error 'json-schema-error :message "the text is false, a schema with no class"))
    (register-defs ctx table)
    (when (needs-validator-p table :deep t :lookup (%ref-lookup ctx) :class t)
      (setf (compile-ctx-validator ctx) (%document-validator table draft)))
    ;; refuse a clash before any class changes
    (%claim-class ctx (compile-ctx-root-name ctx) table)
    (maphash (lambda (k v) (%claim-class ctx (%name-symbol k ctx) v))
             (compile-ctx-defs ctx))
    (%ensure-shell ctx (compile-ctx-root-name ctx))
    (maphash (lambda (k v)
               (declare (ignore v))
               (%ensure-shell ctx k))
             (compile-ctx-defs ctx))
    (%fill-class ctx (compile-ctx-root-name ctx) table)
    (flet ((fill-defs (tagged)
             (maphash (lambda (k v)
                        (let ((sym (%name-symbol k ctx)))
                          (when (and (eq tagged (and (tagged-node-p v) t))
                                     (not (gethash sym (compile-ctx-filled ctx))))
                            (%fill-class ctx k v))))
                      (compile-ctx-defs ctx))))
      ;; unions first: they make their variants subclasses (#52)
      (fill-defs t)
      (fill-defs nil))
    (find-class (compile-ctx-root-name ctx))))

;;; Delegation to the validator ----------------------------------------------------

(defparameter +clos-mapped-keywords+
  '("type" "properties" "required" "title" "description" "$ref" "$defs" "definitions"
    "$schema" "$id" "$comment" "default" "discriminator" "enum" "const" "anyOf"
    "minLength" "maxLength" "minItems" "maxItems" "minimum" "maximum" "pattern"
    "items" "format" "readOnly" "writeOnly" "examples" "deprecated")
  "Keywords COMPILE-SCHEMA turns into schema-class slots and types.")

(defparameter +slot-option-keywords+
  '("minLength" "maxLength" "minItems" "maxItems" "minimum" "maximum" "pattern")
  "Keywords PROPERTY-SLOT turns into options of the slot: they check the slot's
   own value, nothing in its items or anyOf (#60).")

(defun %object-mapped-p (node class)
  "True when a class checks the properties of NODE, no union: NODE is the schema of a
   CLASS, or a slot type that NODE-TYPE-SPEC makes a class for (#61)."
  (or class
      (and (%has-type-p node "object") (%js-get node "properties"))))

(defun %undescribed-required-p (node)
  "True when NODE requires a property that is not in its properties: there is no slot
   to check it (#61)."
  (let ((props (%js-get node "properties")))
    (loop for name being the hash-keys of (required-set node)
            thereis (not (and (hash-table-p props)
                              (nth-value 1 (gethash name props)))))))

(defun needs-validator-p (node &key deep lookup class)
  "True when NODE (or, with DEEP, any schema under it) uses a keyword
   the CLOS mapping cannot express. LOOKUP (see OBJECT-SCHEMA-P): a $ref counts
   when it is written inline or has keywords beside it. CLASS: NODE is the
   schema of a class, not of a slot: its own anyOf is no slot type."
  (labels ((ref-p (n)
             (let* ((ref (gethash "$ref" n))
                    (target (and lookup (stringp ref) (funcall lookup ref))))
               (cond ((null lookup) nil)
                     (target (or (not (%plain-ref n))
                                 (not (object-schema-p target lookup))))
                     (t (and (%root-ref-p ref) (not (%plain-ref n)))))))
           (any-of-p (n place)
             ;; mapped as the type of a slot, and only without a type of its own (#60)
             (and (not (hash-table-p (gethash "discriminator" n)))
                  (or (eq place :class)
                      (loop for key in '("type" "properties" "required" "items" "const" "enum")
                              thereis (nth-value 1 (gethash key n))))))
           (walk (n place) ; :CLASS, :SLOT, or :BELOW, in the items or anyOf of a slot
             (when (hash-table-p n)
               (loop for k being the hash-keys of n using (hash-value v)
                     thereis
                     (cond
                       ((string= k "$ref") (ref-p n))
                       ((string= k "oneOf") (not (hash-table-p (gethash "discriminator" n))))
                       ((and (member k '("required" "properties" "additionalProperties") :test #'string=)
                             (tagged-node-p n))
                        (%union-checks-p n k v))
                       ((string= k "additionalProperties")
                        (or (hash-table-p v)
                            (and (null v) (not (%object-mapped-p n (eq place :class))))))
                       ((string= k "type") ; a class parses objects
                        (and (eq place :class) (not (%has-type-p n "object"))))
                       ((string= k "required")
                        (or (not (%object-mapped-p n (eq place :class)))
                            (%undescribed-required-p n)))
                       ((string= k "items")
                        (cond ((eq v t) nil)
                              ((and (hash-table-p v) (%has-type-p n "array"))
                               (walk v :below))
                              (t t)))
                       ((and (string= k "properties")
                             (not (%object-mapped-p n (eq place :class))))
                        t)
                       ((member k '("properties" "$defs" "definitions") :test #'string=)
                        (and (or deep (string= k "properties"))
                             (hash-table-p v)
                             (loop with place = (if (string= k "properties") :slot :class)
                                   for sub being the hash-values of v
                                   thereis (walk sub place))))
                       ((member k '("const" "enum") :test #'string=)
                        (or (eq place :class) (not (nth-value 1 (%literal-spec n)))))
                       ((string= k "anyOf")
                        (and (vectorp v)
                             (or (any-of-p n place)
                                 (some (lambda (sub) (walk sub :below)) v))))
                       ((member k +slot-option-keywords+ :test #'string=)
                        (case place
                          (:below t)
                          (:slot (not (%slot-option-p k n)))))
                       ((member k +clos-mapped-keywords+ :test #'string=) nil)
                       ((member k '("$dynamicRef" "$recursiveRef") :test #'string=) t)
                       ((uiop:string-prefix-p "$" k) nil)
                       ((or (uiop:string-prefix-p "x-" k) (string= k "nullable")) nil)
                       (t t))))))
    (walk node (if class :class :slot))))

(defun %document-validator (table draft)
  "The validator of the document TABLE, compiled from TABLE itself, not a copy:
   VALIDATOR-FOR-NODE finds the schemas in it by identity (#55)."
  (let* ((validator (compile-validator (make-instance 'json-schema-document :table table)
                                       :draft draft))
         (registry (session-registry (validator-session validator)))
         (resource (cnode-resource (validator-root validator))))
    ;; $defs is no keyword before 2019-09, but COMPILE-SCHEMA reads it in every
    ;; draft: the pointer lookup indexes what the dialect left out
    (dolist (key '("$defs" "definitions") validator)
      (let ((defs (%js-get table key)))
        (when (hash-table-p defs)
          (loop for name being the hash-keys of defs
                do (pointer-lookup registry resource (pointer-string (list key name)))))))))

(defun validator-for-node (validator node)
  "A validator for NODE inside VALIDATOR's document (shares its compile session)."
  (let* ((session (validator-session validator))
         (info (or (registry-info (session-registry session) node)
                   (error 'json-schema-error
                          :message "a compiled class's schema is not part of its document"))))
    (%make-validator :root (compile-node session node info)
                     :document node
                     :draft (validator-draft validator)
                     :session session
                     :max-depth (validator-max-depth validator))))

(defun %check-as (class object)
  "Run the validator of CLASS, if it has one, on OBJECT."
  (let ((validator (gethash class *class-validators*)))
    (when validator
      (validate-instance validator (wire-json (schema-protocol:dump object))))))

(defmethod schema-protocol:validate-object :after ((object schema-object))
  (%check-as (class-of object) object))

;; a value parsed as a union is an instance of a variant: the keywords beside the
;; union's oneOf are in the union's validator (#58)
(defmethod schema-protocol:validate-object-as :after ((schema schema-class)
                                                      (object schema-object))
  (unless (eq schema (class-of object))
    (%check-as schema object)))

(defun pattern-predicate (pattern)
  "ECMA-262 PATTERN → predicate for a schema-protocol :pattern slot option."
  (let* ((scanner (compile-ecma-regex pattern))
         (fn (lambda (value) (and (stringp value) (regex-match-p scanner value)))))
    (setf (gethash fn *pattern-sources*) pattern)
    fn))
