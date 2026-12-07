(in-package #:schema-protocol-json/tests)

(defun %json (text) (json-protocol:decode text))

(deftest output-formats
  (let ((schema (%json "{\"properties\":{\"a\":{\"type\":\"integer\",\"minimum\":3}},\"required\":[\"b\"]}"))
        (bad (%json "{\"a\":1}")))
    (multiple-value-bind (valid out) (evaluate-instance schema bad :output :flag)
      (ng valid)
      (ok (eq nil (gethash "valid" out)))
      (ok (null (nth-value 1 (gethash "errors" out)))))
    (multiple-value-bind (valid out) (evaluate-instance schema bad :output :basic)
      (ng valid)
      (let ((locs (map 'list (lambda (u) (gethash "keywordLocation" u)) (gethash "errors" out))))
        (ok (member "/properties/a/minimum" locs :test #'string=))
        (ok (member "/required" locs :test #'string=)))
      (let ((unit (find "/properties/a/minimum" (gethash "errors" out)
                        :key (lambda (u) (gethash "keywordLocation" u)) :test #'string=)))
        (ok (string= "/a" (gethash "instanceLocation" unit)))
        (ok (string= "#/properties/a/minimum" (gethash "absoluteKeywordLocation" unit)))))
    (multiple-value-bind (valid out) (evaluate-instance schema bad :output :detailed)
      (ng valid)
      (ok (= 2 (length (gethash "errors" out)))))
    (ok (evaluate-instance schema (%json "{\"a\":5,\"b\":0}") :output :basic))))

(deftest output-through-ref
  (let* ((schema (%json "{\"$id\":\"https://example.com/root\",\"$defs\":{\"n\":{\"type\":\"number\"}},\"items\":{\"$ref\":\"#/$defs/n\"}}"))
         (out (nth-value 1 (evaluate-instance schema (%json "[1,\"x\"]") :output :basic)))
         (unit (find "/items/$ref/type" (gethash "errors" out)
                     :key (lambda (u) (gethash "keywordLocation" u)) :test #'string=)))
    (ok unit)
    (ok (string= "https://example.com/root#/$defs/n/type"
                 (gethash "absoluteKeywordLocation" unit)))
    (ok (string= "/1" (gethash "instanceLocation" unit)))))

(deftest validation-error-issues
  (let ((schema (%json "{\"properties\":{\"a\":{\"type\":\"string\"}}}")))
    (handler-case (progn (validate-instance schema (%json "{\"a\":1}")) (ok nil))
      (json-schema-validation-error (e)
        (let ((issue (first (schema-validation-error-issues e))))
          (ok (equal '("a") (schema-issue-path issue))))
        (ok (hash-table-p (json-schema-validation-error-output e)))))))

(deftest dialect-selection
  ;; 2020-12 default: items is the schema for all items after prefixItems
  (let ((schema (%json "{\"items\":[{\"type\":\"string\"}]}")))
    (ok (signals (compile-validator schema) 'json-schema-invalid-schema))
    (ok (valid-instance-p (compile-validator schema :draft :draft-07) #("a" 1)))
    (ng (valid-instance-p (compile-validator schema :draft :draft-07) #(1))))
  (let ((v (compile-validator (%json "{\"$schema\":\"http://json-schema.org/draft-04/schema#\",\"minimum\":3,\"exclusiveMinimum\":true}"))))
    (ok (eq :draft-04 (validator-draft v)))
    (ng (valid-instance-p v 3))
    (ok (valid-instance-p v 4)))
  (ok (eq :2019-09 (validator-draft (compile-validator (%json "{\"$schema\":\"https://json-schema.org/draft/2019-09/schema\"}")))))
  (ok (eq :2020-12 (validator-draft (compile-validator (%json "{}"))))))

(deftest unknown-dialect-restart
  (let ((schema (%json "{\"$schema\":\"https://example.com/nope\",\"type\":\"string\"}")))
    (ok (signals (compile-validator schema) 'json-schema-unknown-dialect))
    (let ((v (handler-bind ((json-schema-unknown-dialect
                              (lambda (c) (use-value :draft-07 c))))
               (compile-validator schema))))
      (ok (eq :draft-07 (validator-draft v)))
      (ng (valid-instance-p v 1)))))

(deftest unknown-vocabulary
  (let ((registry (make-schema-registry)))
    (register-schema "https://example.com/meta"
                     (%json "{\"$schema\":\"https://json-schema.org/draft/2020-12/schema\",\"$id\":\"https://example.com/meta\",\"$vocabulary\":{\"https://json-schema.org/draft/2020-12/vocab/core\":true,\"https://example.com/vocab/x\":true}}")
                     :registry registry)
    (ok t))
  (ok (signals (register-schema "https://example.com/meta2"
                                (%json "{\"$schema\":\"https://example.com/meta\"}")
                                :registry (let ((r (make-schema-registry)))
                                            (handler-bind ((json-schema-unknown-vocabulary #'continue))
                                              (register-schema "https://example.com/meta"
                                                               (%json "{\"$schema\":\"https://json-schema.org/draft/2020-12/schema\",\"$vocabulary\":{\"https://example.com/vocab/x\":true}}")
                                                               :registry r))
                                            r))
               'json-schema-unknown-vocabulary)))

(deftest ref-errors-and-restarts
  (let ((schema (%json "{\"$ref\":\"https://example.com/missing.json\"}")))
    (ok (signals (compile-validator schema) 'json-schema-ref-error))
    (let ((v (handler-bind ((json-schema-ref-error
                              (lambda (c) (use-value (%json "{\"type\":\"integer\"}") c))))
               (compile-validator schema))))
      (ok (valid-instance-p v 1))
      (ng (valid-instance-p v "x")))
    (let ((v (handler-bind ((json-schema-ref-error
                              (lambda (c)
                                (declare (ignore c))
                                (invoke-restart (find-symbol "REGISTER-SCHEMA" :schema-protocol-json)
                                                (%json "{\"type\":\"string\"}")))))
               (compile-validator schema))))
      (ok (valid-instance-p v "x"))))
  (let ((registry (make-schema-registry)))
    (register-schema "https://example.com/n.json" (%json "{\"type\":\"number\"}") :registry registry)
    (let ((v (compile-validator (%json "{\"items\":{\"$ref\":\"https://example.com/n.json\"}}")
                                :registry registry)))
      (ok (valid-instance-p v #(1 2.5)))
      (ng (valid-instance-p v #(1 "2")))))
  ;; a function resolver stands in for a remote fetch
  (let ((v (compile-validator (%json "{\"$ref\":\"https://example.com/s.json\"}")
                              :resolver (lambda (uri)
                                          (when (string= uri "https://example.com/s.json")
                                            (%json "{\"maxLength\":2}"))))))
    (ok (valid-instance-p v "ab"))
    (ng (valid-instance-p v "abc"))))

(deftest limits
  (ok (signals (valid-instance-p (%json "{\"$ref\":\"#\"}") 1) 'json-schema-ref-cycle))
  (ok (signals (valid-instance-p (%json "{\"$defs\":{\"a\":{\"$ref\":\"#/$defs/b\"},\"b\":{\"$ref\":\"#/$defs/a\"}},\"$ref\":\"#/$defs/a\"}") 1)
               'json-schema-ref-cycle))
  (let* ((schema (%json "{\"items\":{\"$ref\":\"#\"}}"))
         (deep (let ((x #())) (dotimes (i 50 x) (setf x (vector x)))))
         (tight (compile-validator schema :max-depth 20)))
    (ok (valid-instance-p schema deep))
    (ok (signals (valid-instance-p tight deep) 'json-schema-limit-error))))

(deftest regex-translation
  (ok (valid-instance-p (%json "{\"pattern\":\"^\\\\d$\"}") "1"))
  (ng (valid-instance-p (%json "{\"pattern\":\"^\\\\d$\"}") (string (code-char #x09EA))))
  (ng (valid-instance-p (%json "{\"pattern\":\"^abc$\"}") (format nil "abc~%")))
  (ok (valid-instance-p (%json "{\"pattern\":\"^\\\\p{Letter}+$\"}") "école"))
  (ok (valid-instance-p (%json "{\"pattern\":\"^\\\\u00e9$\"}") "é"))
  (ok (valid-instance-p (%json "{\"pattern\":\"^\\\\s$\"}") (string (code-char #xA0))))
  (ok (signals (compile-validator (%json "{\"pattern\":\"(\"}")) 'json-schema-regex-error)))

(deftest format-annotation-default
  (let ((schema (%json "{\"format\":\"ipv4\"}")))
    (ok (valid-instance-p schema "not an ip"))))

(deftest one-compile-many-instances
  (let ((v (compile-validator (%json "{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\"}},\"unevaluatedProperties\":false}"))))
    (ok (loop for i below 200 always (valid-instance-p v (%json (format nil "{\"n\":~D}" i)))))
    (ng (valid-instance-p v (%json "{\"n\":1,\"x\":2}")))))

(deftest pointer-fragment-utf8
  ;; #10: %XX escapes in $ref fragments decode as UTF-8
  (let ((schema (%json "{\"$defs\":{\"é\":{\"type\":\"integer\"}},\"$ref\":\"#/$defs/%C3%A9\"}")))
    (ok (valid-instance-p schema 1))
    (ng (valid-instance-p schema "x"))))
