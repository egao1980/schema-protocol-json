(defpackage #:schema-protocol-json.generated
  (:use))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((pkg (find-package '#:schema-protocol)))
    (dolist (name '("SCHEMA-FORMAT-BACKEND" "REGISTER-SCHEMA-FORMAT"
                    "BACKEND-EMIT-SCHEMA" "BACKEND-PARSE-SCHEMA"))
      (export (intern name pkg) pkg))))

(defpackage #:schema-protocol-json
  (:use #:cl)
  (:nicknames #:stack-schema-json)
  (:import-from #:closer-mop
                #:class-direct-slots
                #:class-direct-superclasses
                #:ensure-class
                #:slot-definition-initfunction
                #:slot-definition-name
                #:slot-definition-type)
  (:import-from #:schema-protocol
                #:schema-of
                #:schema-slots
                #:schema-class
                #:schema-object
                #:schema-class-extra
                #:schema-extra-policy
                #:schema-class-key-style
                #:schema-key-style-policy
                #:schema-class-computes
                #:schema-class-tag
                #:schema-error
                #:find-schema
                #:remove-schema
                #:schema-slot
                #:schema-tag
                #:schema-variants
                #:variant-tag-values
                #:enum-of
                #:enum-members
                #:finalize-schema
                #:type-kind
                #:type-args
                #:sequence-element-type
                #:slot-is-required-p
                #:slot-wire-p
                #:slot-dump-p
                #:slot-wire-key
                #:slot-min-length
                #:slot-max-length
                #:slot-minimum
                #:slot-maximum
                #:slot-format
                #:slot-pattern
                #:slot-description
                #:style-key
                #:json-schema
                #:schema-format-backend
                #:register-schema-format
                #:backend-emit-schema
                #:backend-parse-schema
                #:schema-validation-error
                #:schema-validation-error-issues
                #:make-schema-issue
                #:schema-issue-path
                #:schema-issue-message)
  (:export #:json-schema-error
           #:json-schema-error-message
           #:json-schema-ref-error
           #:json-schema-ref-error-ref
           #:json-schema-document
           #:json-schema-document-p
           #:json-schema-table
           #:json-schema-draft
           #:parse-document
           #:emit
           #:compile-schema
           #:compile-validator
           #:validate-instance
           #:valid-instance-p
           #:json-schema-validator
           #:json-schema-validator-p
           #:json-schema-validation-error
           #:json-schema-validation-error-output
           #:json-schema-invalid-schema
           #:json-schema-invalid-schema-location
           #:json-schema-regex-error
           #:json-schema-regex-error-pattern
           #:json-schema-unknown-dialect
           #:json-schema-unknown-dialect-uri
           #:json-schema-unknown-vocabulary
           #:json-schema-unknown-vocabulary-uri
           #:json-schema-limit-error
           #:json-schema-limit-error-limit
           #:json-schema-limit-error-value
           #:json-schema-ref-cycle
           #:json-schema-ref-cycle-ref
           #:draft-uri
           #:evaluate-instance
           #:validator-draft
           #:*default-draft*
           #:*max-evaluation-depth*
           ;; registry / resolver
           #:schema-registry
           #:make-schema-registry
           #:register-schema
           #:*schema-registry*
           #:*metaschema-registry*
           #:schema-resolver
           #:offline-resolver
           #:http-resolver
           #:make-http-resolver
           #:resolve-schema-uri
           #:*schema-resolver*
           ;; formats / regex
           #:register-format-checker
           #:find-format-checker
           #:install-format-checkers
           #:*format-checkers*
           #:ecma-regex->ppcre
           #:*regex-property-resolver*
           #:json-equal
           #:normalize-json
           #:wire-json
           #:pattern-predicate
           #:needs-validator-p
           #:*max-regex-steps*
           #:json-schema-class-clash
           #:json-schema-unicode-unavailable
           #:json-schema-unicode-unavailable-feature))

(in-package #:schema-protocol-json)
