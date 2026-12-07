(in-package #:schema-protocol-json)

;;; Dialects: draft-04, draft-06, draft-07, 2019-09, 2020-12.

(defvar *default-draft* :2020-12
  "Dialect for schemas without $schema (COMPILE-VALIDATOR :draft overrides).")

(defstruct (dialect (:constructor %make-dialect))
  name            ; :draft-04 … :2020-12
  order           ; 4 6 7 2019 2020
  uri             ; canonical $schema URI
  id-key          ; "id" (draft-04) or "$id"
  vocab-prefix    ; "https://json-schema.org/draft/2020-12/vocab/" or NIL
  default-vocabs) ; vocab names active with the standard meta-schema

(defparameter *dialects*
  (list (%make-dialect :name :draft-04 :order 4 :id-key "id"
                       :uri "http://json-schema.org/draft-04/schema#")
        (%make-dialect :name :draft-06 :order 6 :id-key "$id"
                       :uri "http://json-schema.org/draft-06/schema#")
        (%make-dialect :name :draft-07 :order 7 :id-key "$id"
                       :uri "http://json-schema.org/draft-07/schema#")
        (%make-dialect :name :2019-09 :order 2019 :id-key "$id"
                       :uri "https://json-schema.org/draft/2019-09/schema"
                       :vocab-prefix "https://json-schema.org/draft/2019-09/vocab/"
                       :default-vocabs '("core" "applicator" "validation"
                                         "meta-data" "format" "content"))
        (%make-dialect :name :2020-12 :order 2020 :id-key "$id"
                       :uri "https://json-schema.org/draft/2020-12/schema"
                       :vocab-prefix "https://json-schema.org/draft/2020-12/vocab/"
                       :default-vocabs '("core" "applicator" "unevaluated" "validation"
                                         "meta-data" "format-annotation" "content"))))

(defun canonical-draft (draft)
  "Accept :draft-07 / :draft7 / :7 / \"draft-07\" / :2020-12 / :draft-2020-12 … → dialect name."
  (let ((s (string-downcase (string draft))))
    (cond
      ((member s '("draft-04" "draft4" "draft04" "4" "draft-4") :test #'string=) :draft-04)
      ((member s '("draft-06" "draft6" "draft06" "6" "draft-6") :test #'string=) :draft-06)
      ((member s '("draft-07" "draft7" "draft07" "7" "draft-7") :test #'string=) :draft-07)
      ((member s '("2019-09" "draft-2019-09" "draft2019-09" "2019") :test #'string=) :2019-09)
      ((member s '("2020-12" "draft-2020-12" "draft2020-12" "2020") :test #'string=) :2020-12)
      (t (error 'json-schema-unknown-dialect :uri draft
                                             :message "unknown draft designator")))))

(defun find-dialect (draft)
  (let ((name (canonical-draft draft)))
    (find name *dialects* :key #'dialect-name)))

(defun %schema-uri-key (uri)
  "Strip scheme and trailing # so http/https and # variants compare equal."
  (let* ((u (string-right-trim "#" uri))
         (p (search "://" u)))
    (if p (subseq u (+ p 3)) u)))

(defun dialect-for-uri (uri)
  "Standard meta-schema URI → dialect, or NIL."
  (when (stringp uri)
    (let ((key (%schema-uri-key uri)))
      (find-if (lambda (d) (string= key (%schema-uri-key (dialect-uri d))))
               *dialects*))))

(defun draft-uri (draft)
  (dialect-uri (find-dialect draft)))

(defun draft>= (dialect order)
  (>= (dialect-order dialect) order))

;;; Vocabularies (2019-09 / 2020-12) -----------------------------------------

(defparameter *vocabulary-keywords*
  '(("core" "$id" "$schema" "$anchor" "$ref" "$recursiveRef" "$recursiveAnchor"
     "$dynamicRef" "$dynamicAnchor" "$vocabulary" "$comment" "$defs")
    ("applicator" "prefixItems" "items" "additionalItems" "contains"
     "additionalProperties" "properties" "patternProperties" "dependentSchemas"
     "propertyNames" "if" "then" "else" "allOf" "anyOf" "oneOf" "not"
     ;; 2019-09 keeps these in applicator
     "unevaluatedItems" "unevaluatedProperties")
    ("unevaluated" "unevaluatedItems" "unevaluatedProperties")
    ("validation" "type" "const" "enum" "multipleOf" "maximum" "exclusiveMaximum"
     "minimum" "exclusiveMinimum" "maxLength" "minLength" "pattern" "maxItems"
     "minItems" "uniqueItems" "maxContains" "minContains" "maxProperties"
     "minProperties" "required" "dependentRequired")
    ("format" "format")
    ("format-annotation" "format")
    ("format-assertion" "format")
    ("content" "contentEncoding" "contentMediaType" "contentSchema")
    ("meta-data" "title" "description" "default" "deprecated" "readOnly"
     "writeOnly" "examples"))
  "Vocabulary name → keywords. Applicator lists the 2019-09 unevaluated pair;
   2020-12 moves them to \"unevaluated\" (see KEYWORD-VOCAB).")

(defun keyword-vocab (dialect keyword)
  (if (and (= (dialect-order dialect) 2020)
           (member keyword '("unevaluatedItems" "unevaluatedProperties") :test #'string=))
      "unevaluated"
      (car (find-if (lambda (entry) (member keyword (cdr entry) :test #'string=))
                    *vocabulary-keywords*))))

(defun vocab-name (dialect uri)
  "Vocabulary URI → short name when it belongs to DIALECT's standard set."
  (let ((prefix (dialect-vocab-prefix dialect)))
    (when (and prefix (>= (length uri) (length prefix))
               (string= prefix uri :end2 (length prefix)))
      (let ((name (subseq uri (length prefix))))
        (when (find name *vocabulary-keywords* :key #'car :test #'string=)
          name)))))
