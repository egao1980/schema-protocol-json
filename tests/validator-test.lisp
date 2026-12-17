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

(deftest lisp-lists-are-arrays
  ;; #27: a plain list is a JSON array, in schemas and in instances
  (ng (valid-instance-p '(:type "object" :required ("name")) (make-hash-table :test 'equal)))
  (ng (valid-instance-p '(:type "object" :required #("name")) (make-hash-table :test 'equal)))
  (ng (valid-instance-p (%json "{\"maxItems\":1,\"items\":{\"type\":\"string\"}}") '(1 2 3)))
  (ng (valid-instance-p (%json "{\"items\":{\"type\":\"string\"}}") '(1 2 3)))
  (ok (valid-instance-p (%json "{\"maxItems\":3,\"items\":{\"type\":\"integer\"}}") '(1 2 3)))
  (ok (valid-instance-p '(:|allOf| #((:type "integer")) :|enum| (2 4)) 4))
  (ng (valid-instance-p '(:|allOf| #((:type "integer")) :|enum| (2 4)) 3)))

(deftest keyword-value-types
  ;; #27: a keyword value of the wrong JSON type is an invalid schema
  (dolist (text '("{\"required\":\"name\"}" "{\"maxLength\":\"3\"}" "{\"minItems\":-1}"
                  "{\"maxItems\":1.5}" "{\"allOf\":{}}" "{\"properties\":[]}"
                  "{\"type\":3}" "{\"pattern\":1}" "{\"uniqueItems\":\"yes\"}"
                  "{\"multipleOf\":0}" "{\"enum\":1}" "{\"required\":[1]}"))
    (ok (signals (compile-validator (%json text)) 'json-schema-invalid-schema) text))
  (ok (valid-instance-p (%json "{\"maxLength\":3.0,\"required\":[]}") "abc")))

(defun %pattern-p (pattern string)
  (valid-instance-p (%json (format nil "{\"pattern\":~S}" pattern)) string))

(deftest regex-negated-class-escapes
  ;; #28: \D \W \S inside brackets are the ECMA complements
  (let ((cyrillic (format nil "p~Cypal" (code-char #x430)))
        (arabic-3 (string (code-char #x663)))
        (nbsp (string (code-char #xA0))))
    (ok (%pattern-p "^[^\\W_]+$" "abc1"))
    (ng (%pattern-p "^[^\\W_]+$" cyrillic))
    (ng (%pattern-p "^[^\\W_]+$" arabic-3))
    (ng (%pattern-p "^[^\\W_]+$" "a_b"))
    (ok (%pattern-p "^[\\W]$" "é"))
    (ng (%pattern-p "^[\\W]$" "a"))
    (ok (%pattern-p "^[\\S]$" "a"))
    (ng (%pattern-p "^[\\S]$" nbsp))
    (ok (%pattern-p "^[^\\S]$" nbsp))
    (ng (%pattern-p "^[^\\S]$" "a"))
    (ok (%pattern-p "^[\\D]$" arabic-3))
    (ng (%pattern-p "^[\\D]$" "3"))
    (ok (%pattern-p "^[\\Dx]$" "x"))
    (ok (%pattern-p "^[a\\S]+$" "ab"))))

(defun %seconds-since (start)
  (/ (- (get-internal-real-time) start) internal-time-units-per-second))

(deftest unique-items-near-linear
  ;; #30: objects and arrays hash over their contents
  (let ((v (compile-validator (%json "{\"uniqueItems\":true}")))
        (objs (coerce (loop for i below 50000 collect (%ht "id" i)) 'vector))
        (arrs (coerce (loop for i below 20000 collect (vector 0 0 0 0 i)) 'vector))
        (start (get-internal-real-time)))
    (ok (valid-instance-p v objs))
    (ok (valid-instance-p v arrs))
    (ok (< (%seconds-since start) 2))
    ;; equal objects in another key order, 1 = 1.0, nested
    (let ((dups (coerce (loop for i below 20 collect (%ht "k" i)) 'vector)))
      (setf (aref dups 19) (%ht "k" 3.0d0))
      (ng (valid-instance-p v dups))
      (setf (aref dups 19) (%ht "a" 1 "b" (vector 1 (%ht "c" 2))))
      (setf (aref dups 18) (%ht "b" (vector 1.0d0 (%ht "c" 2)) "a" 1))
      (ng (valid-instance-p v dups))
      (setf (aref dups 18) (%ht "b" (vector 1 (%ht "c" 3)) "a" 1))
      (ok (valid-instance-p v dups)))))

(deftest regex-step-limit
  ;; #33: catastrophic backtracking stops with a limit error
  (let ((v (compile-validator (%json "{\"pattern\":\"^(a+)+$\"}")))
        (start (get-internal-real-time)))
    (ok (signals (valid-instance-p v (format nil "~A!" (make-string 40 :initial-element #\a)))
                 'json-schema-limit-error))
    (ok (< (%seconds-since start) 5))
    (ok (valid-instance-p v (make-string 100000 :initial-element #\a)))
    (ok (valid-instance-p (%json "{\"pattern\":\"^(ab|c)*$\"}")
                          (with-output-to-string (s) (dotimes (i 2000) (write-string "abc" s)))))))

(deftest regex-recursion-limit
  ;; #35: a long string on a repeated group: a limit error or an answer, never a storage condition
  (let ((v (compile-validator (%json "{\"pattern\":\"^(ab|c)*$\"}")))
        (long (with-output-to-string (s) (dotimes (i 20000) (write-string "abc" s))))
        (start (get-internal-real-time)))
    (dotimes (round 3)
      (let ((outcome (handler-case (if (valid-instance-p v long) :valid :invalid)
                       (json-schema-limit-error (e) (json-schema-limit-error-limit e))
                       (storage-condition () :storage-condition))))
        (ok (member outcome '(:valid :regex-stack)) (format nil "round ~D: ~S" round outcome))))
    (ok (< (%seconds-since start) 10))
    (ok (valid-instance-p v "ababcc"))
    (ng (valid-instance-p v "abd"))))

(deftest regex-unknown-script
  ;; #33: an unknown script name is a pattern error and interns nothing
  (let ((name (format nil "Zzqq_Nosuch~36R" (random (expt 36 8) (make-random-state t)))))
    (ok (signals (compile-validator (%json (format nil "{\"pattern\":\"\\\\p{Script=~A}\"}" name)))
                 'json-schema-regex-error))
    (ng (find-symbol (string-upcase (substitute #\- #\_ name)) :keyword)))
  (ok (%pattern-p "^\\p{Script=Greek}+$" "αβ"))
  (ng (%pattern-p "^\\p{Script=Greek}+$" "ab")))
