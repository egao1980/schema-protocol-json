(defsystem "schema-protocol-json"
  :version "0.7.0"
  :description "JSON Schema parse/generate/validate for schema-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "schema-protocol" "0.2.3") "closer-mop" "cl-ppcre"
               (:version "quri" "0.7.3") (:version "json-protocol" "0.3.0")
               (:version "json-backend-jzon" "0.3.1")
               (:version "unicode-protocol" "0.2.0")
               (:version "json-patch" "0.1.0")
               ;; The best Unicode backend for this Lisp: ICU where cl-stack-icu has
               ;; natives, else the implementation's tables, else cl-unicode (cl-stack#932).
               (:version "cl-stack-unicode" "0.1.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "json")
               (:file "uri")
               (:file "dialects")
               (:file "document")
               (:file "regex")
               (:file "registry")
               (:file "formats")
               (:file "validator")
               (:file "emit")
               (:file "compile")
               (:file "protocol")
               (:module "metaschemas"
                :pathname "../metaschemas"
                :components ((:static-file "draft-04.json")
                             (:static-file "draft-06.json")
                             (:static-file "draft-07.json")
                             (:static-file "2019-09/schema.json")
                             (:static-file "2020-12/schema.json"))))
  :in-order-to ((test-op (test-op "schema-protocol-json/tests"))))

(defsystem "schema-protocol-json/formats"
  :description "Built-in JSON Schema format checkers on stack libraries"
  :depends-on ("schema-protocol-json"
               (:version "datetime-protocol" "0.7.0")
               (:version "ip-protocol" "0.1.1")
               (:version "cl-stack-idna" "0.4.0")
               (:version "cl-stack-unicode" "0.1.0")
               (:version "mail-protocol" "0.4.0"))
  :pathname "src"
  :components ((:file "formats-stack")))

(defsystem "schema-protocol-json/http"
  :description "Remote $ref over HTTP(S) through http-protocol (opt-in resolver)"
  :depends-on ("schema-protocol-json" (:version "http-protocol" "0.7.3")
               (:version "ip-protocol" "0.2.1"))
  :pathname "src"
  :components ((:file "http-resolver")))

(defsystem "schema-protocol-json/tests"
  :depends-on ("schema-protocol-json" "schema-protocol-json/formats"
               "schema-protocol-json/http"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "json-schema-test")
               (:file "validate-test")
               (:file "validator-test")
               (:file "formats-test")
               (:file "clos-test")
               (:file "suite")
               (:file "node-export")
               (:file "suite-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
