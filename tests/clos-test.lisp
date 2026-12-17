(in-package #:schema-protocol-json/tests)

(defun %slot (obj name)
  (slot-value obj (intern name (symbol-package (class-name (class-of obj))))))

(deftest compile-one-of-exactly-one
  (let ((class (compile-schema
                (%json "{\"type\":\"object\",\"properties\":{\"v\":{\"oneOf\":[{\"type\":\"number\"},{\"type\":\"integer\"}]}},\"required\":[\"v\"]}")
                :name 'one-of-holder)))
    (ok (= 1.5 (%slot (schema-protocol:parse class (%ht "v" 1.5)) "V")))
    ;; 1 is both a number and an integer: oneOf fails
    (ok (signals (schema-protocol:parse class (%ht "v" 1)) 'schema-validation-error))
    (ok (signals (schema-protocol:parse class (%ht "v" "x")) 'schema-validation-error))))

(deftest compile-pattern
  (let ((class (compile-schema
                (%json "{\"type\":\"object\",\"properties\":{\"code\":{\"type\":\"string\",\"pattern\":\"^[A-Z]{3}$\"}},\"required\":[\"code\"]}")
                :name 'pattern-holder)))
    (ok (string= "ABC" (%slot (schema-protocol:parse class (%ht "code" "ABC")) "CODE")))
    (ok (signals (schema-protocol:parse class (%ht "code" "abc")) 'schema-validation-error))
    ;; ECMA $ : no match before a trailing newline
    (ok (signals (schema-protocol:parse class (%ht "code" (format nil "ABC~%")))
                 'schema-validation-error))
    (ok (equal "^[A-Z]{3}$"
               (gethash "pattern" (gethash "code" (gethash "properties" (emit class))))))))

(deftest compile-delegates-unmapped-keywords
  (let ((class (compile-schema
                (%json "{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\",\"multipleOf\":5,\"not\":{\"const\":10}},\"tags\":{\"type\":\"array\",\"items\":{\"type\":\"string\"},\"uniqueItems\":true}}}")
                :name 'delegated-holder)))
    (ok (schema-protocol:parse class (%ht "n" 15 "tags" #("a" "b"))))
    (ok (signals (schema-protocol:parse class (%ht "n" 7)) 'schema-validation-error))
    (ok (signals (schema-protocol:parse class (%ht "n" 10)) 'schema-validation-error))
    (ok (signals (schema-protocol:parse class (%ht "tags" #("a" "a"))) 'schema-validation-error))))

(deftest compile-schema-name-clash
  ;; #31: another document's definition of the same name does not redefine the class
  (let* ((a-text "{\"title\":\"clash31-root\",\"type\":\"object\",
  \"properties\":{\"item\":{\"$ref\":\"#/$defs/Clash31item\"}},\"required\":[\"item\"],
  \"$defs\":{\"Clash31item\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}},
    \"required\":[\"name\"],\"additionalProperties\":false}}}")
         (b (%json "{\"title\":\"clash31-other\",\"type\":\"object\",
  \"$defs\":{\"Clash31item\":{\"type\":\"object\",\"properties\":{\"evil\":{\"type\":\"integer\"}}}}}"))
         (root (compile-schema (%json a-text))))
    (ok (signals (compile-schema b) 'json-schema-class-clash))
    (ok (schema-protocol:parse root (%ht "item" (%ht "name" "x"))))
    (ok (signals (schema-protocol:parse root (%ht "item" (%ht "evil" 1)))
                 'schema-validation-error))
    ;; the same document again (a fresh decode) is no clash
    (ok (eq root (compile-schema (%json a-text))))
    ;; its own package: no clash
    (let ((pkg (make-package (format nil "CLASH31-~D" (random 1000000)) :use '())))
      (unwind-protect
           (ok (compile-schema b :package pkg))
        (delete-package pkg)))
    ;; CONTINUE redefines on purpose
    (ok (handler-bind ((json-schema-class-clash #'continue))
          (prog1 (compile-schema b)
            ;; and back, so the test can run again in the same image
            (compile-schema (%json a-text)))))))

(defun %same-verdicts (source emitted docs)
  "Docs on which SOURCE and EMITTED (JSON Schema tables) disagree."
  (let ((a (compile-validator source))
        (b (compile-validator emitted)))
    (remove-if (lambda (doc)
                 (eq (valid-instance-p a doc) (valid-instance-p b doc)))
               docs)))

(deftest emit-compiled-keeps-delegated-keywords
  ;; #19: emit of a compiled class writes back what its validator checks
  (let* ((src (%json "{\"$schema\": \"https://json-schema.org/draft/2020-12/schema\",
  \"title\": \"emit19-customer\", \"type\": \"object\",
  \"properties\": {
    \"contact\": {\"oneOf\": [{\"type\": \"string\", \"pattern\": \"@\"},
                             {\"type\": \"string\", \"pattern\": \"^[+]?[0-9 ]+$\"}]},
    \"tags\": {\"type\": \"array\", \"items\": {\"type\": \"string\"}, \"uniqueItems\": true}}}"))
         (class (compile-schema src))
         (emitted (normalize-json (emit class :draft :2020-12)))
         (props (gethash "properties" emitted))
         (contact (gethash "contact" props)))
    (ok (= 2 (length (gethash "oneOf" contact))))
    (ok (null (nth-value 1 (gethash "anyOf" contact))))
    (ok (equal "@" (gethash "pattern" (aref (gethash "oneOf" contact) 0))))
    (ok (gethash "uniqueItems" (gethash "tags" props)))
    (ok (valid-instance-p (%meta-validator :2020-12) emitted))
    (let ((v (compile-validator emitted)))
      (dolist (doc (list (%ht "contact" "call me") (%ht "tags" #("a" "a"))))
        (ok (signals (schema-protocol:parse class doc) 'schema-validation-error))
        (ng (valid-instance-p v doc)))
      (ok (valid-instance-p v (%ht "contact" "a@b" "tags" #("a" "b")))))))

(deftest emit-compiled-keeps-refs-and-class-keywords
  ;; #19: refs inside copied keywords point at emitted defs; class-level
  ;; allOf / patternProperties / not survive; emit to another draft
  (let* ((src (%json "{\"type\": \"object\", \"title\": \"emit19-card\",
  \"definitions\": {\"emit19-phone\": {\"type\": \"string\", \"pattern\": \"^[0-9]+$\"},
                    \"emit19-either\": {\"oneOf\": [{\"type\": \"integer\"}, {\"type\": \"boolean\"}]}},
  \"properties\": {
    \"contact\": {\"oneOf\": [{\"$ref\": \"#/definitions/emit19-phone\"},
                             {\"type\": \"string\", \"pattern\": \"@\"}]},
    \"flag\": {\"$ref\": \"#/definitions/emit19-either\"},
    \"n\": {\"type\": \"integer\", \"multipleOf\": 5}},
  \"patternProperties\": {\"^x-\": {\"type\": \"integer\"}},
  \"not\": {\"required\": [\"forbidden\"]},
  \"allOf\": [{\"required\": [\"contact\"]}]}"))
         (class (compile-schema src))
         (docs (list (%ht "contact" "123")
                     (%ht "contact" "a@b")
                     (%ht "contact" "abc")
                     (%ht)
                     (%ht "contact" "123" "x-a" 1)
                     (%ht "contact" "123" "x-a" "s")
                     (%ht "contact" "123" "forbidden" 1)
                     (%ht "contact" "123" "flag" 1)
                     (%ht "contact" "123" "flag" "s")
                     (%ht "contact" "123" "n" 10)
                     (%ht "contact" "123" "n" 7))))
    (dolist (draft '(:draft-07 :2020-12))
      (let* ((emitted (normalize-json (emit class :draft draft)))
             (defs (gethash (if (eq draft :2020-12) "$defs" "definitions") emitted))
             (ref (gethash "$ref" (aref (gethash "oneOf" (gethash "contact" (gethash "properties" emitted))) 0))))
        (ok (valid-instance-p (%meta-validator draft) emitted)
            (format nil "valid against the ~A meta-schema" draft))
        (ok (equal (if (eq draft :2020-12) "#/$defs/emit19-phone" "#/definitions/emit19-phone") ref))
        (ok (equal "string" (gethash "type" (gethash "emit19-phone" defs))))
        (ok (null (%same-verdicts src emitted docs))
            (format nil "source and ~A emit agree on every document" draft))))))

(deftest emit-default
  ;; #13: constant slot defaults are written as "default"
  (defschema %js-paging ()
    (limit integer :minimum 1 :maximum 100 :default 10)
    (order keyword :default :asc)
    (strict boolean :default nil))
  (let ((props (gethash "properties" (emit '%js-paging))))
    (ok (eql 10 (gethash "default" (gethash "limit" props))))
    (ok (equal "asc" (gethash "default" (gethash "order" props))))
    (ok (multiple-value-bind (v p) (gethash "default" (gethash "strict" props))
          (and p (null v))))))

(defun %meta-validator (draft)
  (compile-validator (%ht "$ref" (draft-uri draft))))

(deftest emitted-schemas-match-meta-schema
  (defschema %meta-addr ()
    (city string :min-length 1))
  (defschema %meta-user ()
    (name string :min-length 1)
    (age integer :minimum 0 :optional t :default 0)
    (address %meta-addr)
    (tags (vector string) :min-length 1)
    (color (member :red :blue))
    (note (or :null string) :optional t)
    (:extra :forbid))
  (defschema %meta-shape ()
    (kind keyword)
    (:tag kind))
  (defschema %meta-circ (%meta-shape)
    (kind (eql :circ) :default :circ)
    (r number))
  (ng (valid-instance-p (%meta-validator :2020-12) (%ht "type" 12))
      "meta-schema check rejects a bad schema")
  (dolist (draft '(:draft-04 :draft-06 :draft-07 :2019-09 :2020-12))
    (let ((meta (%meta-validator draft)))
      (dolist (name '(%meta-user %meta-addr %meta-shape))
        (let ((schema (normalize-json (emit name :draft draft))))
          (ok (valid-instance-p meta schema)
              (format nil "~A emitted as ~A is valid against its meta-schema" name draft))
          ;; and the emitted schema itself compiles
          (ok (compile-validator schema)))))))
