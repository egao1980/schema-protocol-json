(in-package #:schema-protocol-json/tests)

(defun %ht (&rest plist)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on plist by #'cddr
          do (setf (gethash k ht) v))
    ht))

(deftest emit-object
  (defschema %js-addr ()
    (city string))
  (defschema %js-user ()
    (name string :min-length 1)
    (age integer :minimum 0 :optional t)
    (address %js-addr)
    (tags (vector string))
    (:compute label (self)
      (slot-value self 'name))
    (:extra :forbid))
  (let ((js (emit '%js-user)))
    (ok (equal "object" (gethash "type" js)))
    (ok (equal "http://json-schema.org/draft-07/schema#" (gethash "$schema" js)))
    (ok (equalp #("name" "address" "tags") (gethash "required" js)))
    (ok (eq nil (gethash "additionalProperties" js)))
    (let ((props (gethash "properties" js)))
      (ok (equal "string" (gethash "type" (gethash "name" props))))
      (ok (= 1 (gethash "minLength" (gethash "name" props))))
      (ok (equal "#/definitions/%25js-addr" (gethash "$ref" (gethash "address" props))))
      (ok (eq t (gethash "readOnly" (gethash "label" props)))))
    (ok (hash-table-p (gethash "%js-addr" (gethash "definitions" js))))
    (ok (hash-table-p (json-schema '%js-user)))))

(deftest emit-union-enum
  (defschema %js-opt ()
    (color (member :red :blue))
    (note (or :null string) :optional t))
  (let* ((js (emit '%js-opt))
         (props (gethash "properties" js)))
    (ok (equalp #("red" "blue") (gethash "enum" (gethash "color" props))))
    (ok (vectorp (gethash "anyOf" (gethash "note" props))))))

(deftest compile-and-parse
  (let* ((doc (%ht "type" "object"
                   "additionalProperties" nil
                   "required" #("name")
                   "properties" (%ht "name" (%ht "type" "string" "minLength" 1)
                                     "age" (%ht "type" "integer" "minimum" 0))))
         (class (compile-schema doc :name 'compiled-person))
         (obj (schema-protocol:parse class (%ht "name" "Ada" "age" 36))))
    (ok (equal "Ada" (slot-value obj (intern "NAME" (symbol-package (class-name class))))))
    (ok (signals (schema-protocol:parse class (%ht "age" 1))
                 'schema-validation-error))
    (ok (signals (schema-protocol:parse class (%ht "name" "Ada" "x" 1))
                 'schema-validation-error))))

(deftest emit-compile-roundtrip
  (defschema %rt-note ()
    (title string)
    (body (or :null string) :optional t)
    (:extra :forbid))
  (let* ((js (emit '%rt-note))
         (class (compile-schema js :name 'rt-note))
         (obj (schema-protocol:parse class (%ht "title" "hi" "body" :null))))
    (ok (equal "hi" (slot-value obj (intern "TITLE" (symbol-package (class-name class))))))
    (ok (eq :null (slot-value obj (intern "BODY" (symbol-package (class-name class))))))))

(deftest parse-document-and-ref
  (let* ((addr (%ht "type" "object"
                    "properties" (%ht "city" (%ht "type" "string"))
                    "required" #("city")
                    "additionalProperties" nil))
         (doc (%ht "type" "object"
                   "$defs" (%ht "addr" addr)
                   "properties" (%ht "home" (%ht "$ref" "#/$defs/addr"))
                   "required" #("home")
                   "additionalProperties" nil))
         (parsed (parse-document doc))
         (class (compile-schema parsed :name 'has-home))
         (obj (schema-protocol:parse class
                                     (%ht "home" (%ht "city" "London")))))
    (ok (json-schema-document-p parsed))
    (ok (equal "object" (gethash "type" (json-schema-table parsed))))
    (let ((home (slot-value obj (intern "HOME" (symbol-package (class-name class))))))
      (ok (equal "London" (slot-value home (intern "CITY" (symbol-package (class-name (class-of home))))))))))

(deftest emit-tagged-union
  (defschema %js-shape ()
    (kind keyword)
    (:tag kind))
  (defschema %js-circ (%js-shape)
    (kind (eql :circ) :default :circ)
    (r number))
  (defschema %js-rect (%js-shape)
    (kind (eql :rect) :default :rect)
    (w number))
  (let* ((js (emit '%js-shape))
         (disc (gethash "discriminator" js))
         (one-of (gethash "oneOf" js)))
    (ok (vectorp one-of))
    (ok (equal "kind" (gethash "propertyName" disc)))
    (ok (equal "#/definitions/%25js-circ" (gethash "circ" (gethash "mapping" disc))))))

(deftest compile-discriminator
  (let* ((circ (%ht "type" "object"
                    "properties" (%ht "kind" (%ht "const" "circ")
                                      "r" (%ht "type" "number"))
                    "required" #("kind" "r")
                    "additionalProperties" nil))
         (rect (%ht "type" "object"
                    "properties" (%ht "kind" (%ht "const" "rect")
                                      "w" (%ht "type" "number"))
                    "required" #("kind" "w")
                    "additionalProperties" nil))
         (doc (%ht "oneOf" (vector (%ht "$ref" "#/$defs/circ")
                                   (%ht "$ref" "#/$defs/rect"))
                   "discriminator" (%ht "propertyName" "kind"
                                        "mapping" (%ht "circ" "#/$defs/circ"
                                                       "rect" "#/$defs/rect"))
                   "$defs" (%ht "circ" circ "rect" rect)))
         (class (compile-schema doc :name 'compiled-shape))
         (obj (schema-protocol:parse class (%ht "kind" "circ" "r" 1.5))))
    (ok (schema-tag class))
    (ok (equal "circ" (string-downcase (symbol-name (class-name (class-of obj))))))
    (ok (signals (schema-protocol:parse class (%ht "kind" "nope"))
                 'schema-validation-error))))

(deftest format-registry
  (defschema %reg-js ()
    (name string))
  (let ((via-gf (json-schema '%reg-js))
        (via-reg (emit-schema '%reg-js :format :json)))
    (ok (equal (gethash "type" via-gf) "object"))
    (ok (equal (gethash "type" via-reg) "object"))
    (ok (equalp (gethash "required" via-gf) (gethash "required" via-reg))))
  (let ((class (parse-schema (%ht "type" "object"
                                  "additionalProperties" nil
                                  "required" #("name")
                                  "properties" (%ht "name" (%ht "type" "string")))
                             :format :json
                             :name 'reg-compiled-js)))
    (ok (schema-class-p class))
    (ok (equal "Ada" (slot-value (schema-protocol:parse class (%ht "name" "Ada"))
                                 (intern "NAME" (symbol-package (class-name class))))))))

(deftest emit-array-length-on-container-only
  ;; schema-protocol 0.2.3: :min-length / :max-length bound the array,
  ;; not its items. Items keep format and range.
  (defschema %js-lists ()
    (names (vector string) :min-length 2 :max-length 5)
    (mails (vector string) :min-length 1 :format :email)
    (scores (vector integer) :minimum 0)
    (grid (vector (vector string)) :min-length 1)
    (maybe (or :null (vector string)) :min-length 1 :optional t)
    (:extra :forbid))
  (let* ((props (gethash "properties" (emit '%js-lists)))
         (names (gethash "names" props))
         (items (gethash "items" names)))
    (ok (= 2 (gethash "minItems" names)))
    (ok (= 5 (gethash "maxItems" names)))
    (ok (equal "string" (gethash "type" items)))
    (ok (null (nth-value 1 (gethash "minLength" items))))
    (ok (null (nth-value 1 (gethash "maxLength" items))))
    (ok (equal "email" (gethash "format" (gethash "items" (gethash "mails" props)))))
    (ok (eql 0 (gethash "minimum" (gethash "items" (gethash "scores" props)))))
    (let ((inner (gethash "items" (gethash "grid" props))))
      (ok (= 1 (gethash "minItems" (gethash "grid" props))))
      (ok (null (nth-value 1 (gethash "minItems" inner))))
      (ok (null (nth-value 1 (gethash "minLength" (gethash "items" inner))))))
    (let ((arr (find "array" (gethash "anyOf" (gethash "maybe" props))
                     :key (lambda (h) (gethash "type" h)) :test #'equal)))
      (ok (= 1 (gethash "minItems" arr)))
      (ok (null (nth-value 1 (gethash "minLength" (gethash "items" arr))))))))

(deftest array-length-roundtrip
  (defschema %rt-tags ()
    (tags (vector string) :min-length 2)
    (:extra :forbid))
  (let* ((class (compile-schema (emit '%rt-tags) :name 'rt-tags))
         (again (gethash "tags" (gethash "properties" (emit class)))))
    (ok (= 2 (gethash "minItems" again)))
    (ok (null (nth-value 1 (gethash "minLength" (gethash "items" again)))))
    (ok (schema-protocol:parse class (%ht "tags" (vector "a" "b"))))
    (ok (signals (schema-protocol:parse class (%ht "tags" (vector "a")))
                 'schema-validation-error))))
