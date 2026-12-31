(in-package #:schema-protocol-json)

(define-condition json-schema-error (schema-error)
  ((message :initarg :message :reader json-schema-error-message :initform nil))
  (:report (lambda (c s)
             (format s "JSON Schema error~@[: ~A~]" (json-schema-error-message c)))))

(define-condition json-schema-ref-error (json-schema-error)
  ((ref :initarg :ref :reader json-schema-ref-error-ref))
  (:report (lambda (c s)
             (format s "Unresolved JSON Schema $ref ~S~@[: ~A~]"
                     (json-schema-ref-error-ref c)
                     (json-schema-error-message c))))
  (:documentation "A $ref / $dynamicRef / $recursiveRef / $schema URI did not resolve.
   Restarts at the signal site: USE-VALUE (a schema to use instead),
   REGISTER-SCHEMA (register a document at the URI, then retry)."))

(define-condition json-schema-invalid-schema (json-schema-error)
  ((schema-location :initarg :schema-location :initform nil
                    :reader json-schema-invalid-schema-location))
  (:report (lambda (c s)
             (format s "Invalid JSON Schema~@[ at ~A~]~@[: ~A~]"
                     (json-schema-invalid-schema-location c)
                     (json-schema-error-message c))))
  (:documentation "A schema keyword has a value the dialect does not allow."))

(define-condition json-schema-regex-error (json-schema-invalid-schema)
  ((pattern :initarg :pattern :reader json-schema-regex-error-pattern)
   (cause :initarg :cause :initform nil :reader json-schema-error-cause))
  (:report (lambda (c s)
             (format s "JSON Schema pattern ~S does not compile~@[: ~A~]"
                     (json-schema-regex-error-pattern c)
                     (json-schema-error-cause c)))))

(define-condition json-schema-unicode-unavailable (json-schema-error)
  ((feature :initarg :feature :reader json-schema-unicode-unavailable-feature))
  (:report (lambda (c s)
             (format s "~A needs Unicode data and no Unicode backend is loaded: add cl-stack-unicode or a unicode-backend-* system to your application"
                     (json-schema-unicode-unavailable-feature c))))
  (:documentation "FEATURE (a \\p{…} of a pattern, or a format with its value) cannot be
answered without a Unicode backend. The schema and the instance are not at fault."))

(define-condition json-schema-class-clash (json-schema-error)
  ((name :initarg :name :reader json-schema-class-clash-name))
  (:report (lambda (c s)
             (format s "COMPILE-SCHEMA would redefine ~S, compiled from another schema~@[: ~A~]"
                     (json-schema-class-clash-name c)
                     (json-schema-error-message c))))
  (:documentation "COMPILE-SCHEMA was about to redefine a class made from a different
   schema (another document with the same title or definition name). Pass
   :PACKAGE to keep the documents apart. Restart CONTINUE redefines the class."))

(define-condition json-schema-unknown-dialect (json-schema-error)
  ((uri :initarg :uri :reader json-schema-unknown-dialect-uri))
  (:report (lambda (c s)
             (format s "Unknown JSON Schema dialect ~S~@[: ~A~]"
                     (json-schema-unknown-dialect-uri c)
                     (json-schema-error-message c))))
  (:documentation "$schema names neither a standard nor a registered meta-schema.
   Restart USE-VALUE takes a draft keyword (:2020-12, :draft-07, …)."))

(define-condition json-schema-unknown-vocabulary (json-schema-error)
  ((vocabulary :initarg :vocabulary :reader json-schema-unknown-vocabulary-uri))
  (:report (lambda (c s)
             (format s "Meta-schema requires unknown vocabulary ~S"
                     (json-schema-unknown-vocabulary-uri c))))
  (:documentation "$vocabulary lists an unknown vocabulary as required (true).
   Restart CONTINUE ignores it."))

(define-condition json-schema-limit-error (json-schema-error)
  ((limit :initarg :limit :reader json-schema-limit-error-limit)
   (value :initarg :value :initform nil :reader json-schema-limit-error-value))
  (:report (lambda (c s)
             (format s "JSON Schema evaluation limit ~S exceeded~@[ (~A)~]~@[: ~A~]"
                     (json-schema-limit-error-limit c)
                     (json-schema-limit-error-value c)
                     (json-schema-error-message c))))
  (:documentation "Evaluation went past *MAX-EVALUATION-DEPTH* (:max-depth)."))

(define-condition json-schema-ref-cycle (json-schema-limit-error)
  ((ref :initarg :ref :reader json-schema-ref-cycle-ref))
  (:default-initargs :limit :ref-cycle)
  (:report (lambda (c s)
             (format s "JSON Schema $ref cycle at ~S: the same schema is applied to the same instance again"
                     (json-schema-ref-cycle-ref c)))))

(define-condition json-schema-validation-error (schema-validation-error)
  ((output :initarg :output :initform nil :reader json-schema-validation-error-output))
  (:documentation "Instance failed JSON Schema validation. ISSUES use schema-issue loc paths;
   OUTPUT is the basic output unit (hash-table) when available."))
