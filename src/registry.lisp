(in-package #:schema-protocol-json)

;;; Schema resources, $id / $anchor indexing, registries and resolvers.

(defvar *schema-registry*)
(defvar *metaschema-registry*)

(defstruct (schema-resource (:conc-name resource-))
  (uri "" :type string)            ; absolute base URI, no fragment ("" = anonymous root)
  node                             ; resource root JSON node
  dialect                          ; DIALECT struct
  vocabs                           ; active vocabulary names, NIL = dialect defaults
  (anchors (make-hash-table :test #'equal))
  (dynamic-anchors (make-hash-table :test #'equal))
  (recursive-anchor-p nil))

(defstruct (node-info (:conc-name info-))
  resource                         ; SCHEMA-RESOURCE the node belongs to
  (pointer "" :type string)        ; JSON pointer from the resource root
  dialect
  vocabs)

(defun info-location (info)
  "Absolute location: resource URI + # + pointer."
  (concatenate 'string (resource-uri (info-resource info)) "#" (info-pointer info)))

(defstruct (schema-registry (:constructor %make-schema-registry (&key parent)))
  parent
  (resources (make-hash-table :test #'equal))   ; uri → SCHEMA-RESOURCE
  (infos (make-hash-table :test #'eq)))          ; node → NODE-INFO

(defun make-schema-registry (&key (parent *schema-registry*))
  "New registry. Lookups fall back to PARENT (default: *SCHEMA-REGISTRY*)."
  (%make-schema-registry :parent parent))

(defun registry-resource (registry uri)
  (loop for r = registry then (schema-registry-parent r)
        while r
        do (let ((res (gethash uri (schema-registry-resources r))))
             (when res (return res)))))

(defun registry-info (registry node)
  (loop for r = registry then (schema-registry-parent r)
        while r
        do (let ((info (gethash node (schema-registry-infos r))))
             (when info (return info)))))

;;; Resolvers -------------------------------------------------------------------

(defclass schema-resolver () ()
  (:documentation "Fetches schema documents the registry does not hold."))

(defclass offline-resolver (schema-resolver) ()
  (:documentation "Default: never fetches. Unknown URIs signal JSON-SCHEMA-REF-ERROR."))

(defgeneric resolve-schema-uri (resolver uri)
  (:documentation "Return the JSON document for absolute URI (no fragment), or NIL.")
  (:method ((resolver null) uri) (declare (ignore uri)) nil)
  (:method ((resolver offline-resolver) uri) (declare (ignore uri)) nil)
  (:method ((resolver function) uri) (funcall resolver uri)))

(defvar *schema-resolver* (make-instance 'offline-resolver)
  "Resolver used by COMPILE-VALIDATOR when :resolver is not given.")

;;; Subschema positions per dialect ---------------------------------------------

(defun subschema-keywords (dialect)
  "Alist keyword → kind (:schema :array :map :items :deps) for DIALECT."
  (let ((o (dialect-order dialect)))
    (append
     '(("additionalProperties" . :schema) ("not" . :schema)
       ("allOf" . :array) ("anyOf" . :array) ("oneOf" . :array)
       ("properties" . :map) ("patternProperties" . :map) ("definitions" . :map))
     (if (>= o 2020)
         '(("items" . :schema) ("prefixItems" . :array))
         '(("items" . :items) ("additionalItems" . :schema)))
     (when (>= o 6) '(("contains" . :schema) ("propertyNames" . :schema)))
     (when (>= o 7) '(("if" . :schema) ("then" . :schema) ("else" . :schema)))
     (if (>= o 2019)
         '(("$defs" . :map) ("dependentSchemas" . :map)
           ("unevaluatedItems" . :schema) ("unevaluatedProperties" . :schema)
           ("contentSchema" . :schema))
         '(("dependencies" . :deps))))))

(defun map-subschemas (dialect node fn)
  "Call FN with (child pointer-suffix-tokens) for each subschema of NODE."
  (dolist (entry (subschema-keywords dialect))
    (multiple-value-bind (v present) (gethash (car entry) node)
      (when present
        (let ((k (car entry)))
          (ecase (cdr entry)
            (:schema (funcall fn v (list k)))
            (:array (when (json-array-p v)
                      (loop for x across v for i from 0
                            do (funcall fn x (list k i)))))
            (:items (if (json-array-p v)
                        (loop for x across v for i from 0
                              do (funcall fn x (list k i)))
                        (funcall fn v (list k))))
            (:map (when (json-object-p v)
                    (maphash (lambda (pk pv) (funcall fn pv (list k pk))) v)))
            (:deps (when (json-object-p v)
                     (maphash (lambda (pk pv)
                                (unless (json-array-p pv)
                                  (funcall fn pv (list k pk))))
                              v)))))))))

;;; Dialect of a resource ---------------------------------------------------------

(defvar *indexing-resolver* nil)

(defun %vocabularies-of (metaschema-resource)
  "Active vocabulary names declared by a meta-schema's $vocabulary, or NIL (defaults)."
  (let* ((node (resource-node metaschema-resource))
         (dialect (resource-dialect metaschema-resource))
         (vocab (and (json-object-p node) (gethash "$vocabulary" node))))
    (when (and (json-object-p vocab) (dialect-vocab-prefix dialect))
      (let ((names '()))
        (maphash (lambda (uri required)
                   (let ((name (vocab-name dialect uri)))
                     (cond
                       (name (push name names))
                       ((eq required t)
                        (cerror "Ignore the vocabulary"
                                'json-schema-unknown-vocabulary :vocabulary uri)))))
                 vocab)
        (or names (list "core"))))))

(defun schema-uri-dialect (registry uri default)
  "$schema URI → (values dialect vocabs). DEFAULT is a DIALECT for fallbacks."
  (declare (ignore default))
  (or (let ((d (dialect-for-uri uri))) (and d (values d nil)))
      (let ((res (or (registry-resource registry (normalize-schema-uri uri))
                     (fetch-resource registry (normalize-schema-uri uri) nil))))
        (if res
            (values (resource-dialect res) (%vocabularies-of res))
            (restart-case
                (error 'json-schema-unknown-dialect :uri uri)
              (use-value (draft)
                :report "Use a draft designator instead"
                (values (find-dialect draft) nil)))))))

;;; Indexing --------------------------------------------------------------------------

(defun %make-resource (registry uri node dialect vocabs)
  (let ((res (make-schema-resource :uri uri :node node :dialect dialect :vocabs vocabs)))
    (setf (gethash uri (schema-registry-resources registry)) res)
    res))

(defun index-document (registry node uri &key dialect vocabs)
  "Register JSON document NODE retrieved from URI (\"\" for an anonymous root).
   DIALECT (a DIALECT struct) applies when NODE has no $schema. Returns the resource."
  (let ((dialect (or dialect (find-dialect *default-draft*))))
    (multiple-value-bind (dialect vocabs)
        (let ((s (and (json-object-p node) (gethash "$schema" node))))
          (if (stringp s)
              (schema-uri-dialect registry s dialect)
              (values dialect vocabs)))
      (let ((res (%make-resource registry (uri-base uri) node dialect vocabs)))
        (index-node registry node res "" dialect vocabs t)
        (or (registry-resource registry (uri-base uri)) res)))))

(defun %id-of (node dialect)
  (let ((id (gethash (dialect-id-key dialect) node)))
    (when (and (stringp id)
               ;; ≤ draft-07: $ref siblings are ignored, $id included
               (not (and (< (dialect-order dialect) 2019)
                         (nth-value 1 (gethash "$ref" node)))))
      id)))

(defun index-node (registry node resource pointer dialect vocabs &optional root-p)
  (when (json-object-p node)
    (when (gethash node (schema-registry-infos registry))
      (return-from index-node nil))
    (let ((id (%id-of node dialect)))
      ;; embedded resources may switch dialect (2019-09+)
      (let ((s (gethash "$schema" node)))
        (when (and (stringp s) id (not root-p))
          (multiple-value-setq (dialect vocabs) (schema-uri-dialect registry s dialect))
          (setf id (%id-of node dialect))))
      (when id
        (multiple-value-bind (base frag) (uri-split (uri-resolve (resource-uri resource) id))
          (when (and (plusp (length base))
                     (string/= base (resource-uri resource)))
            (if root-p
                ;; the retrieval URI and the $id name the same resource
                (setf (resource-uri resource) base
                      (gethash base (schema-registry-resources registry)) resource)
                (let ((existing (gethash base (schema-registry-resources registry))))
                  (setf resource
                        (if (and existing (eq (resource-node existing) node))
                            existing
                            (%make-resource registry base node dialect vocabs))
                        pointer ""))))
          (when (and frag (plusp (length frag)) (not (pointer-fragment-p frag))
                     (< (dialect-order dialect) 2019))
            (setf (gethash frag (resource-anchors resource)) node))))
      (when (>= (dialect-order dialect) 2019)
        (let ((anchor (gethash "$anchor" node)))
          (when (stringp anchor)
            (setf (gethash anchor (resource-anchors resource)) node)))
        (when (>= (dialect-order dialect) 2020)
          (let ((anchor (gethash "$dynamicAnchor" node)))
            (when (stringp anchor)
              (setf (gethash anchor (resource-anchors resource)) node)
              (setf (gethash anchor (resource-dynamic-anchors resource)) node))))
        (when (and (= (dialect-order dialect) 2019)
                   (eq (gethash "$recursiveAnchor" node) t)
                   (string= pointer ""))
          (setf (resource-recursive-anchor-p resource) t)))
      (setf (gethash node (schema-registry-infos registry))
            (make-node-info :resource resource :pointer pointer
                            :dialect dialect :vocabs vocabs))
      (map-subschemas dialect node
                      (lambda (child tokens)
                        (index-node registry child resource
                                    (concatenate 'string pointer (pointer-string tokens))
                                    dialect vocabs))))))

;;; Lookup --------------------------------------------------------------------------

(defun fetch-resource (registry uri resolver)
  "Ask RESOLVER (or *INDEXING-RESOLVER*) for URI; index the document into REGISTRY."
  (let* ((resolver (or resolver *indexing-resolver*))
         (doc (and (plusp (length uri)) (resolve-schema-uri resolver uri))))
    (when doc
      (index-document registry (normalize-json doc) uri))))

(defun lookup-uri (registry uri &key resolver)
  "Absolute URI with optional fragment → (values node info found-p)."
  (multiple-value-bind (base frag) (uri-split uri)
    (let ((res (or (registry-resource registry base)
                   (fetch-resource registry base resolver))))
      (when res
        (let ((frag (and frag (fragment-decode frag))))
          (cond
            ((or (null frag) (string= frag ""))
             (values (resource-node res) (registry-info registry (resource-node res)) t))
            ((pointer-fragment-p frag)
             (pointer-lookup registry res frag))
            (t
             (multiple-value-bind (node found) (gethash frag (resource-anchors res))
               (when found
                 (values node (registry-info registry node) t))))))))))

(defun pointer-lookup (registry resource fragment)
  (let* ((root (resource-node resource))
         (node root)
         (info (registry-info registry root))
         (rest '()))
    (dolist (tok (handler-case (parse-pointer fragment)
                   (json-patch:json-pointer-error () (return-from pointer-lookup nil))))
      (multiple-value-bind (next ok) (pointer-step node tok)
        (unless ok (return-from pointer-lookup nil))
        (setf node next)
        (let ((ni (and (json-object-p node) (registry-info registry node))))
          (if ni
              (setf info ni rest '())
              (setf rest (append rest (list tok)))))))
    (cond
      ((or (null rest) (not (json-object-p node)))
       (values node
               (if (null rest)
                   info
                   (make-node-info :resource (info-resource info)
                                   :pointer (concatenate 'string (info-pointer info)
                                                         (pointer-string rest))
                                   :dialect (info-dialect info)
                                   :vocabs (info-vocabs info)))
               t))
      (t
       ;; a schema reached only by pointer (unknown keyword): index it on demand
       (index-node registry node (info-resource info)
                   (concatenate 'string (info-pointer info) (pointer-string rest))
                   (info-dialect info) (info-vocabs info))
       (values node (registry-info registry node) t)))))

;;; Bundled meta-schemas --------------------------------------------------------------

(defparameter +metaschema-files+
  '(("draft-04.json" :draft-04) ("draft-06.json" :draft-06) ("draft-07.json" :draft-07)
    ("2019-09/schema.json" :2019-09) ("2019-09/meta/core.json" :2019-09)
    ("2019-09/meta/applicator.json" :2019-09) ("2019-09/meta/validation.json" :2019-09)
    ("2019-09/meta/meta-data.json" :2019-09) ("2019-09/meta/format.json" :2019-09)
    ("2019-09/meta/content.json" :2019-09)
    ("2020-12/schema.json" :2020-12) ("2020-12/meta/core.json" :2020-12)
    ("2020-12/meta/applicator.json" :2020-12) ("2020-12/meta/unevaluated.json" :2020-12)
    ("2020-12/meta/validation.json" :2020-12) ("2020-12/meta/meta-data.json" :2020-12)
    ("2020-12/meta/format-annotation.json" :2020-12)
    ("2020-12/meta/format-assertion.json" :2020-12)
    ("2020-12/meta/content.json" :2020-12)))

(defun %metaschema-dir ()
  (asdf:system-relative-pathname "schema-protocol-json" "metaschemas/"))

(defun %read-json-file (path)
  (json-protocol:decode (uiop:read-file-string path :external-format :utf-8)))

(defun make-metaschema-registry ()
  "Registry holding the bundled official meta-schemas (offline)."
  (let ((registry (%make-schema-registry :parent nil))
        (docs '()))
    ;; register every document first so cross-references resolve while indexing
    (dolist (entry +metaschema-files+)
      (let* ((doc (%read-json-file (merge-pathnames (first entry) (%metaschema-dir))))
             (dialect (find-dialect (second entry)))
             (id (normalize-schema-uri (gethash (dialect-id-key dialect) doc))))
        (%make-resource registry id doc dialect nil)
        (push (list doc id dialect) docs)))
    (dolist (entry (nreverse docs))
      (destructuring-bind (doc id dialect) entry
        (let ((res (gethash id (schema-registry-resources registry))))
          (index-node registry doc res "" dialect nil))))
    registry))

(defvar *metaschema-registry* (make-metaschema-registry)
  "Read-only registry of the bundled meta-schemas.")

(defvar *schema-registry* (%make-schema-registry :parent *metaschema-registry*)
  "Default registry for REGISTER-SCHEMA and COMPILE-VALIDATOR.")

(defun register-schema (uri schema &key (registry *schema-registry*) draft)
  "Make SCHEMA (JSON tree / plist / document) available at URI for $ref."
  (let ((node (table-from-source schema)))
    (index-document registry node uri
                    :dialect (and draft (find-dialect draft)))))
