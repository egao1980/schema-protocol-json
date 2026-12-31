(in-package #:schema-protocol-json/tests)

(defun %ht (&rest plist)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on plist by #'cddr
          do (setf (gethash k ht) v))
    ht))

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

(deftest emit-object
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

(deftest emit-same-downcased-name
  (defschema pet () (name string :required t))
  (defschema schema-protocol-json/tests.other:pet () (chip integer :required t))
  (defschema |pet| () (weight number :required t) (parent (or null |pet|)))
  (defschema |Pet| () (color string :required t))
  (defschema %js-owner ()
    (a pet) (b schema-protocol-json/tests.other:pet) (c |pet|) (d |Pet|) (e pet))
  (let* ((js (emit '%js-owner))
         (props (gethash "properties" js))
         (defs (gethash "definitions" js)))
    (ok (equal '("pet" "schema-protocol-json/tests.other.pet" "schema-protocol-json/tests.pet"
                 "schema-protocol-json/tests.pet-2")
               (sort (loop for key being the hash-keys of defs collect key) #'string<))
        "one definition per class")
    (ok (equal "#/definitions/pet" (gethash "$ref" (gethash "a" props))) "the first keeps its name")
    (ok (equal (gethash "$ref" (gethash "a" props)) (gethash "$ref" (gethash "e" props))))
    (testing "each reference means its own class"
      (let ((v (compile-validator js))
            (rex "{\"name\":\"Rex\"}") (chip "{\"chip\":7}") (red "{\"color\":\"red\"}")
            (heavy "{\"weight\":2,\"parent\":{\"weight\":3,\"parent\":null}}"))
        (flet ((valid-p (a b c d)
                 (valid-instance-p
                  v (json-protocol:decode
                     (format nil "{\"a\":~A,\"b\":~A,\"c\":~A,\"d\":~A,\"e\":~A}" a b c d a)))))
          (ok (valid-p rex chip heavy red))
          (ng (valid-p rex rex heavy red))
          (ng (valid-p rex chip chip red))
          (ng (valid-p rex chip heavy heavy))))))
  (testing "variants of a tagged schema"
    (defschema %js-beast () (kind keyword) (:tag kind))
    (defschema beast (%js-beast) (kind (eql :one) :default :one))
    (defschema |beast| (%js-beast) (kind (eql :two) :default :two))
    (let ((mapping (gethash "mapping" (gethash "discriminator" (emit '%js-beast)))))
      (ng (equal (gethash "one" mapping) (gethash "two" mapping))))))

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

;; #52
(deftest compile-union-after-its-variants
  (let* ((package (make-package (gensym "UNION-ORDER") :use '()))
         (class (compile-schema
                 (%ht "$ref" "#/$defs/shape"
                      "$defs" (%ht "box" (%ht "type" "object"
                                              "properties" (%ht "kind" (%ht "const" "box")
                                                                "w" (%ht "type" "number")))
                                   "shape" (%ht "oneOf" (vector (%ht "$ref" "#/$defs/box"))
                                                "discriminator" (%ht "propertyName" "kind"))))
                 :name "DOCUMENT" :package package))
         (shape (find-class (find-symbol "SHAPE" package))))
    (declare (ignore class))
    (ok (string= "BOX" (symbol-name
                        (class-name
                         (class-of (schema-protocol:parse shape (%ht "kind" "box" "w" 2)))))))))

(deftest compile-inline-objects-of-one-name
  (flet ((object (key &rest more)
           (apply #'%ht "type" "object"
                  "properties" (%ht key (%ht "type" "integer")) more)))
    (let* ((package (make-package (gensym "INLINE-NAMES") :use '()))
           (class (compile-schema
                   (%ht "type" "object"
                        "properties"
                        (%ht "content" (object "x" "required" #("x"))
                             "a" (%ht "type" "object"
                                      "properties" (%ht "content" (object "y")))
                             "b" (%ht "type" "object"
                                      "properties" (%ht "content" (object "y")))))
                   :name "DOCUMENT" :package package)))
      (ok (schema-protocol:parse class (%ht "content" (%ht "x" 1)
                                            "a" (%ht "content" (%ht "y" 1)))))
      (ok (signals (schema-protocol:parse class (%ht "content" (%ht "y" 1)))
                   'schema-validation-error))
      (ok (find-class (find-symbol "CONTENT-2" package)))
      (ng (find-symbol "CONTENT-3" package) "equal schemas share a class"))))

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

(defun %number-keywords (type &key options (draft :draft-07))
  "The emitted schema of a slot of TYPE with OPTIONS: (keyword value ...) without the type."
  (let ((node (gethash "n" (gethash "properties"
                                    (emit (make-schema nil `((n ,type ,@options))) :draft draft)))))
    (loop for key in '("minimum" "exclusiveMinimum" "maximum" "exclusiveMaximum")
          for (value found) = (multiple-value-list (gethash key node))
          when found collect key and collect value)))

(deftest-parametrize emit-type-bounds
    ;; the bounds of a compound numeric type (#43)
    ((type options expected)
     ('(integer 1 20) '() '("minimum" 1 "maximum" 20))
     ('(real 0 1) '() '("minimum" 0 "maximum" 1))
     ('(float 0.5 2.5) '() '("minimum" 0.5 "maximum" 2.5))
     ('(real 1/2) '() '("minimum" 0.5d0))
     ('(integer (0) 5) '() '("exclusiveMinimum" 0 "maximum" 5))
     ('(integer 0 (5)) '() '("minimum" 0 "exclusiveMaximum" 5))
     ('(integer * 5) '() '("maximum" 5))
     ('(integer 1 *) '() '("minimum" 1))
     ('(integer * *) '() '())
     ('integer '() '())
     ;; :minimum / :maximum narrow the type; the wider one is not emitted
     ('(integer 1 20) '(:minimum 5 :maximum 10) '("minimum" 5 "maximum" 10))
     ('(integer 1 20) '(:minimum 0 :maximum 30) '("minimum" 1 "maximum" 20))
     ('(integer (0) (9)) '(:minimum 0 :maximum 9) '("exclusiveMinimum" 0 "exclusiveMaximum" 9))
     ('(integer (0)) '(:minimum 1) '("minimum" 1)))
  (ok (equalp expected (%number-keywords type :options options))))

(deftest emit-type-bounds-draft-04
  ;; draft-04 has exclusiveMinimum as a flag of minimum
  (ok (equalp '("minimum" 0 "exclusiveMinimum" t "maximum" 5)
              (%number-keywords '(integer (0) 5) :draft :draft-04))))

(deftest emitted-bounds-accept-what-parse-accepts
  (let* ((class (make-schema nil '((n (integer (0) 5)) (m (or null (integer 1 3)) :optional t))))
         (schema (emit class)))
    (loop for (n m) in '((0 1) (1 1) (5 3) (6 1) (3 4) (2 0))
          for object = (%ht "n" n "m" m)
          for parsed = (handler-case (and (parse class object) t)
                         (schema-validation-error () nil))
          do (ok (eq parsed (and (valid-instance-p schema object) t))
                 (format nil "n ~D, m ~D: ~:[refused~;accepted~] by both" n m parsed)))))
