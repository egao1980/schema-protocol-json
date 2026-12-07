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
