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

;;; #55: a class made from a $defs / definitions entry has that entry's validator

(defun %json* (text)
  "TEXT decoded as JSON, with ' written for the double quote."
  (%json (substitute #\" #\' text)))

(defun %call-with-package (function)
  (let ((package (make-package (format nil "DEFS55-~D" (random 1000000000)) :use '())))
    (unwind-protect (funcall function package)
      (delete-package package))))

(defun %verdict (class doc)
  "How CLASS (a class or its name) parses DOC: :ACCEPTED, or :REJECTED by the
   JSON Schema validator or the slot types."
  (handler-case (progn (schema-protocol:parse class doc) :accepted)
    (schema-protocol:schema-validation-error () :rejected)))

(defun %entry-verdicts (entry doc &key draft id (defs "$defs"))
  "Verdicts on DOC of the class made from the definition ENTRY, of a definition
   with a property that refers to it, of the root class with such a property, and
   of a definition with ENTRY inline as a property."
  (%call-with-package
   (lambda (package)
     (flet ((holder (property)
              (%ht "type" "object" "properties" (%ht "item" property)))
            (class-named (name)
              (find-class (find-symbol name package))))
       (let* ((ref (%ht "$ref" (format nil "#/~A/box" defs)))
              (document (holder ref)))
         (setf (gethash defs document)
               (%ht "box" entry "holder" (holder ref) "inline" (holder entry)))
         (when id (setf (gethash "$id" document) id))
         (compile-schema document :name "doc" :package package :draft draft)
         (let ((held (%ht "item" doc)))
           (list (%verdict (class-named "BOX") doc)
                 (%verdict (class-named "HOLDER") held)
                 (%verdict (class-named "DOC") held)
                 (%verdict (class-named "INLINE") held))))))))

(defparameter *entry-keywords*
  ;; keyword, draft, entry, a document it accepts, one it rejects
  '(("multipleOf" nil "{'type':'object','properties':{'v':{'type':'integer','multipleOf':2}}}"
     "{'v':4}" "{'v':3}")
    ("allOf" nil "{'type':'object','properties':{'v':{'type':'integer'}},'allOf':[{'properties':{'v':{'minimum':5}}}]}"
     "{'v':6}" "{'v':1}")
    ("oneOf" nil "{'type':'object','properties':{'v':{'oneOf':[{'type':'integer'},{'type':'number','minimum':5}]}}}"
     "{'v':1}" "{'v':6}")
    ("not" nil "{'type':'object','properties':{'v':{'type':'integer','not':{'const':3}}}}"
     "{'v':4}" "{'v':3}")
    ("if" nil "{'type':'object','properties':{'a':{'type':'integer'},'b':{'type':'integer'}},'if':{'properties':{'a':{'const':1}}},'then':{'required':['b']},'else':{'properties':{'b':{'maximum':5}}}}"
     "{'a':1,'b':9}" "{'a':1}")
    ("else" nil "{'type':'object','properties':{'a':{'type':'integer'},'b':{'type':'integer'}},'if':{'properties':{'a':{'const':1}}},'then':{'required':['b']},'else':{'properties':{'b':{'maximum':5}}}}"
     "{'a':2,'b':4}" "{'a':2,'b':9}")
    ("uniqueItems" nil "{'type':'object','properties':{'v':{'type':'array','items':{'type':'integer'},'uniqueItems':true}}}"
     "{'v':[1,2]}" "{'v':[1,1]}")
    ("patternProperties" nil "{'type':'object','properties':{'v':{'type':'integer'}},'patternProperties':{'^n':{'type':'integer'}}}"
     "{'v':1,'n1':2}" "{'v':1,'n1':'x'}")
    ("additionalProperties" nil "{'type':'object','properties':{'v':{'type':'integer'}},'additionalProperties':{'type':'integer'}}"
     "{'v':1,'w':2}" "{'v':1,'w':'x'}")
    ("prefixItems" nil "{'type':'object','properties':{'v':{'type':'array','prefixItems':[{'type':'integer'}]}}}"
     "{'v':[1,'x']}" "{'v':['x']}")
    ("items-tuple" :draft-07 "{'type':'object','properties':{'v':{'type':'array','items':[{'type':'integer'}],'additionalItems':false}}}"
     "{'v':[1]}" "{'v':['x']}")
    ("additionalItems" :draft-07 "{'type':'object','properties':{'v':{'type':'array','items':[{'type':'integer'}],'additionalItems':false}}}"
     "{'v':[1]}" "{'v':[1,2]}")
    ("contains" nil "{'type':'object','properties':{'v':{'type':'array','contains':{'const':1}}}}"
     "{'v':[2,1]}" "{'v':[2]}")
    ("minContains" nil "{'type':'object','properties':{'v':{'type':'array','contains':{'const':1},'minContains':2}}}"
     "{'v':[1,1]}" "{'v':[1,2]}")
    ("maxContains" nil "{'type':'object','properties':{'v':{'type':'array','contains':{'const':1},'maxContains':1}}}"
     "{'v':[1,2]}" "{'v':[1,1]}")
    ("exclusiveMinimum" nil "{'type':'object','properties':{'v':{'type':'integer','exclusiveMinimum':3}}}"
     "{'v':4}" "{'v':3}")
    ("exclusiveMaximum" nil "{'type':'object','properties':{'v':{'type':'integer','exclusiveMaximum':3}}}"
     "{'v':2}" "{'v':3}")
    ("minProperties" nil "{'type':'object','properties':{'a':{'type':'integer'},'b':{'type':'integer'}},'minProperties':2}"
     "{'a':1,'b':2}" "{'a':1}")
    ("maxProperties" nil "{'type':'object','properties':{'a':{'type':'integer'},'b':{'type':'integer'}},'maxProperties':1}"
     "{'a':1}" "{'a':1,'b':2}")
    ("propertyNames" nil "{'type':'object','properties':{'a':{'type':'integer'}},'propertyNames':{'maxLength':2}}"
     "{'a':1,'bc':2}" "{'a':1,'bcd':2}")
    ("dependentRequired" nil "{'type':'object','properties':{'a':{'type':'integer'},'b':{'type':'integer'}},'dependentRequired':{'a':['b']}}"
     "{'a':1,'b':2}" "{'a':1}")
    ("dependentSchemas" nil "{'type':'object','properties':{'a':{'type':'integer'},'b':{'type':'integer'}},'dependentSchemas':{'a':{'required':['b']}}}"
     "{'b':2}" "{'a':1}")
    ("dependencies" :draft-07 "{'type':'object','properties':{'a':{'type':'integer'},'b':{'type':'integer'}},'dependencies':{'a':['b']}}"
     "{'a':1,'b':2}" "{'a':1}")
    ("unevaluatedProperties" nil "{'type':'object','properties':{'a':{'type':'integer'}},'unevaluatedProperties':false}"
     "{'a':1}" "{'a':1,'b':2}")
    ("unevaluatedItems" nil "{'type':'object','properties':{'v':{'type':'array','prefixItems':[{'type':'integer'}],'unevaluatedItems':false}}}"
     "{'v':[1]}" "{'v':[1,2]}")
    ;; #60: a class has no slot type for its own anyOf
    ("anyOf" nil "{'anyOf':[{'type':'object','properties':{'a':{'type':'integer'}},'required':['a']},{'type':'object','properties':{'b':{'type':'integer'}},'required':['b']}]}"
     "{'b':1}" "{}")
    ("anyOf-value" nil "{'anyOf':[{'type':'object','properties':{'a':{'type':'integer'}},'required':['a']},{'type':'object','properties':{'b':{'type':'integer'}},'required':['b']}]}"
     "{'a':1,'b':2}" "{'a':'x'}")
    ("anyOf-beside-type" nil "{'type':'object','properties':{'a':{'type':'integer'},'b':{'type':'integer'}},'anyOf':[{'required':['a']},{'required':['b']}]}"
     "{'b':1}" "{}")
    ("anyOf-beside-properties" nil "{'type':'object','properties':{'a':{'type':'integer'},'b':{'type':'integer'}},'anyOf':[{'required':['a']},{'required':['b']}]}"
     "{'a':1}" "{'a':1,'b':'x'}")))

(deftest-parametrize definition-class-checks
    ((keyword draft entry good bad) :ids (mapcar #'first *entry-keywords*)
     :rows *entry-keywords*)
  (dolist (defs '("$defs" "definitions"))
    (dolist (id '(nil "https://example.com/defs55.json"))
      (testing (format nil "~A in ~A~@[, $id ~A~]" keyword defs id)
        (flet ((verdicts (doc)
                 (%entry-verdicts (%json* entry) (%json* doc) :draft draft :id id :defs defs)))
          (ok (equal '(:accepted :accepted :accepted :accepted) (verdicts good)))
          (ok (equal '(:rejected :rejected :rejected :rejected) (verdicts bad))))))))

(deftest root-any-of-objects
  ;; #60
  (dolist (entry '("{'anyOf':[{'type':'object','properties':{'a':{'type':'integer'}},'required':['a']},{'type':'object','properties':{'b':{'type':'integer'}},'required':['b']}]}"
                   "{'type':'object','properties':{'a':{'type':'integer'},'b':{'type':'integer'}},'anyOf':[{'required':['a']},{'required':['b']}]}"
                   "{'anyOf':[{'$ref':'#/$defs/a'},{'$ref':'#/$defs/b'}],'$defs':{'a':{'type':'object','properties':{'a':{'type':'integer'}},'required':['a']},'b':{'type':'object','properties':{'b':{'type':'integer'}},'required':['b']}}}"))
    (%call-with-package
     (lambda (package)
       (let ((class (compile-schema (%json* entry) :name "doc" :package package)))
         (ok (eq :accepted (%verdict class (%json* "{'a':1}"))))
         (ok (eq :accepted (%verdict class (%json* "{'b':1}"))))
         (ok (eq :rejected (%verdict class (%json* "{}"))))
         (ok (eq :rejected (%verdict class (%json* "{'a':'x'}")))))))))

(deftest definition-class-without-root-keywords
  ;; the document as openapi-protocol compiles it: definitions, nothing else
  (%call-with-package
   (lambda (package)
     (compile-schema (%json* "{'$defs':{'box':{'type':'object','properties':{'v':{'type':'integer','multipleOf':2}}}}}")
                     :name "doc" :package package)
     (let ((box (find-class (find-symbol "BOX" package))))
       (ok (eq :accepted (%verdict box (%json* "{'v':4}"))))
       (ok (eq :rejected (%verdict box (%json* "{'v':3}"))))))))

(deftest definition-class-of-an-escaped-name
  ;; $defs under draft-07, which has no such keyword; the key needs escaping in a pointer
  (%call-with-package
   (lambda (package)
     (let ((holder (compile-schema (%json* "{'type':'object','properties':{'item':{'$ref':'#/$defs/a~1b~0c%25'}},
  '$defs':{'a/b~c%':{'type':'object','properties':{'v':{'type':'integer','multipleOf':2}}}}}")
                                   :name "doc" :package package :draft :draft-07)))
       (ok (eq :accepted (%verdict holder (%json* "{'item':{'v':4}}"))))
       (ok (eq :rejected (%verdict holder (%json* "{'item':{'v':3}}"))))))))

(deftest definition-class-is-not-checked-as-the-document
  ;; the root's own keywords do not apply to an entry
  (%call-with-package
   (lambda (package)
     (compile-schema (%json* "{'type':'object','properties':{'name':{'type':'string'}},'minProperties':1,'not':{'required':['v']},
  '$defs':{'box':{'type':'object','properties':{'v':{'type':'integer','multipleOf':2}}}}}")
                     :name "doc" :package package)
     (let ((box (find-class (find-symbol "BOX" package))))
       (ok (eq :accepted (%verdict box (%json* "{'v':4}"))))
       (ok (eq :accepted (%verdict box (%json* "{}"))))
       (ok (eq :rejected (%verdict box (%json* "{'v':3}"))))))))

;;; #57: a $ref to an entry that is not an object schema is the entry written
;;; inline; an entry that is only a $ref is its target.

(defun %reference-verdicts (entry doc &key draft id (defs "$defs"))
  "Verdicts on DOC as a property that refers to the definition ENTRY, in a
   definition and in the root; through an alias of ENTRY, and one of the alias; as
   an array item; and with ENTRY inline as the property."
  (%call-with-package
   (lambda (package)
     (labels ((ref (name) (%ht "$ref" (format nil "#/~A/~A" defs name)))
              (holder (property)
                (%ht "type" "object" "properties" (%ht "item" property)))
              (class-named (name)
                (find-class (find-symbol name package))))
       (let ((document (holder (ref "box"))))
         (setf (gethash defs document)
               (%ht "alias2" (ref "alias") "alias" (ref "box")
                    "int" (%ht "type" "integer" "minimum" 3)
                    "holder" (holder (ref "box"))
                    "by-alias" (holder (ref "alias"))
                    "by-alias2" (holder (ref "alias2"))
                    "many" (holder (%ht "type" "array" "items" (ref "box")))
                    "inline" (holder entry)
                    "box" entry))
         (when id (setf (gethash "$id" document) id))
         (compile-schema document :name "doc" :package package :draft draft)
         (let ((held (%ht "item" doc)))
           (list (%verdict (class-named "HOLDER") held)
                 (%verdict (class-named "DOC") held)
                 (%verdict (class-named "BY-ALIAS") held)
                 (%verdict (class-named "BY-ALIAS2") held)
                 (%verdict (class-named "MANY") (%ht "item" (vector doc)))
                 (%verdict (class-named "INLINE") held))))))))

(defparameter *value-entries*
  ;; id, draft, entry, documents it accepts, documents it rejects
  '(("integer" nil "{'type':'integer'}" ("3") ("'x'" "{}"))
    ("bounds" nil "{'type':'integer','minimum':1,'maximum':5}" ("1" "5") ("0" "6"))
    ("multipleOf" nil "{'type':'integer','multipleOf':2}" ("4") ("3"))
    ("string" nil "{'type':'string','minLength':2,'pattern':'^a'}" ("'ab'") ("'a'" "'bb'" "3"))
    ("enum" nil "{'type':'string','enum':['x','y']}" ("'x'") ("'z'"))
    ("array" nil "{'type':'array','items':{'type':'integer'},'maxItems':2}" ("[1,2]") ("[1,2,3]" "['x']"))
    ("array-of-objects" nil "{'type':'array','items':{'type':'object','properties':{'v':{'type':'integer'}},'required':['v']}}"
     ("[]" "[{'v':1}]") ("[{}]" "[{'v':'x'}]"))
    ("nullable-object" nil "{'type':['object','null'],'properties':{'v':{'type':'integer'}},'required':['v']}"
     ("null" "{'v':1}") ("{}" "{'v':'x'}"))
    ("anyOf" nil "{'anyOf':[{'type':'integer'},{'type':'null'}]}" ("3" "null") ("'x'"))
    ("not" nil "{'not':{'type':'string'}}" ("3") ("'x'"))
    ("recursive" nil "{'anyOf':[{'type':'integer'},{'type':'array','items':{'$ref':'#/~A/box'}}]}"
     ("1" "[1,[2,[]]]") ("'x'" "[1,['x']]"))
    ("draft-07" :draft-07 "{'type':'array','items':[{'type':'integer'}]}" ("[1,'x']") ("['x']"))
    ("object" nil "{'type':'object','properties':{'v':{'type':'integer'}},'required':['v'],'minProperties':1}"
     ("{'v':1}") ("{}" "{'v':'x'}"))
    ;; #60: a slot has the options of its own value, not of what is in items / anyOf
    ("items-length" nil "{'type':'array','items':{'type':'string','minLength':2,'maxLength':3}}"
     ("[]" "['ab','abc']") ("['a']" "['ab','abcd']"))
    ("items-pattern" nil "{'type':'array','items':{'type':'string','pattern':'^a'}}" ("['ab']") ("['b']"))
    ("items-bounds" nil "{'type':'array','items':{'type':'number','minimum':1,'maximum':5}}"
     ("[1,2.5,5]") ("[0.5]" "[5.5]"))
    ("items-items" nil "{'type':'array','items':{'type':'array','items':{'type':'integer'},'minItems':1,'maxItems':2}}"
     ("[]" "[[1],[1,2]]") ("[[]]" "[[1,2,3]]"))
    ("items-of-objects" nil "{'type':'array','items':{'type':'object','properties':{'v':{'type':'array','items':{'type':'string','minLength':2}}}}}"
     ("[{'v':['ab']}]") ("[{'v':['a']}]"))
    ("anyOf-length" nil "{'anyOf':[{'type':'string','minLength':3},{'type':'integer','minimum':3}]}"
     ("'abc'" "3") ("'a'" "1"))
    ("const-false" nil "{'const':false}" ("false") ("true" "0" "null" "'x'" "[]"))
    ("const-true" nil "{'const':true}" ("true") ("false" "1"))
    ("const-null" nil "{'const':null}" ("null") ("false" "0"))
    ("anyOf-const-false" nil "{'anyOf':[{'const':false},{'type':'integer'}]}" ("false" "3") ("true" "null"))
    ;; schema-protocol#59: 3 is no object, so the second alternative gets its turn
    ("anyOf-object-or-integer" nil "{'anyOf':[{'type':'object','properties':{'v':{'type':'integer','multipleOf':2}}},{'type':'integer'}]}"
     ("3" "{'v':2}") ("{'v':3}" "'x'"))
    ;; schema-protocol#62: {'v':3} fails the validator of the first alternative and
    ;; matches the second
    ("anyOf-trial" nil "{'anyOf':[{'type':'object','properties':{'v':{'type':'integer','multipleOf':2}}},{'type':'object','properties':{'v':{'type':'integer'}}}]}"
     ("{'v':3}" "{'v':2}") ("{'v':'x'}"))
    ("anyOf-trial-items" nil "{'anyOf':[{'type':'object','properties':{'v':{'type':'array','items':{'type':'string','minLength':2}}}},{'type':'object','properties':{'v':{'type':'array'}}}]}"
     ("{'v':['a']}" "{'v':['ab']}") ("{'v':'a'}"))))

(deftest-parametrize reference-to-a-definition
    ((name draft entry good bad) :ids (mapcar #'first *value-entries*)
     :rows *value-entries*)
  (dolist (defs '("$defs" "definitions"))
    (dolist (id '(nil "https://example.com/defs57.json"))
      (testing (format nil "~A in ~A~@[, $id ~A~]" name defs id)
        (flet ((verdicts (doc)
                 (remove-duplicates
                  (%reference-verdicts (%json* (cl-ppcre:regex-replace-all "~A" entry (list defs))) (%json* doc)
                                       :draft draft :id id :defs defs))))
          (dolist (doc good)
            (ok (equal '(:accepted) (verdicts doc)) (format nil "~A accepts ~A" name doc)))
          (dolist (doc bad)
            (ok (equal '(:rejected) (verdicts doc)) (format nil "~A rejects ~A" name doc))))))))

(deftest-parametrize alias-class
    ((defs) :ids ("defs" "definitions")
     ("$defs")
     ("definitions"))
  ;; an alias, one of an alias and the root as an alias are the target's class
  (flet ((ref (name) (%ht "$ref" (format nil "#/~A/~A" defs name)))
         (box () (%json* "{'type':'object','properties':{'v':{'type':'integer','multipleOf':2}},'required':['v']}")))
    (dolist (entries (list (list "al2" (ref "al") "al" (ref "box") "box" (box))
                           (list "box" (box) "al" (ref "box") "al2" (ref "al"))))
      (%call-with-package
       (lambda (package)
         (let ((source (ref "al2"))
               (names '("BOX" "AL" "AL2" "DOC")))
           (setf (gethash defs source) (apply #'%ht entries))
           ;; compiled again, an alias must not turn into a class of its own
           (loop repeat 2
                 do (compile-schema source :name "doc" :package package)
                    (dolist (name names)
                      (let ((symbol (find-symbol name package)))
                        (ok (eq (find-class (find-symbol "BOX" package)) (find-class symbol))
                            (format nil "~A is BOX" name))
                        (ok (eq :accepted (%verdict symbol (%json* "{'v':2}"))))
                        (ok (eq :rejected (%verdict symbol (%json* "{'v':3}"))))
                        (ok (eq :rejected (%verdict symbol (%ht)))))))
           ;; an alias that becomes a schema leaves its old target alone
           (handler-bind ((json-schema-class-clash #'continue))
             (compile-schema (%json* "{'type':'object','$defs':{'al':{'type':'object','properties':{'w':{'type':'string'}}}}}")
                             :name "other" :package package))
           (ok (eq :accepted (%verdict (find-symbol "AL" package) (%json* "{'w':'x'}"))))
           (ok (eq :accepted (%verdict (find-symbol "BOX" package) (%json* "{'v':2}"))))
           (ok (eq :rejected (%verdict (find-symbol "BOX" package) (%json* "{'v':3}"))))))))))

(deftest alias-of-the-root-name
  ;; {"$ref": "#/definitions/Box"} titled Box, as generators write it
  (%call-with-package
   (lambda (package)
     (let ((class (compile-schema (%json* "{'title':'Box','$ref':'#/$defs/Box',
  '$defs':{'Box':{'type':'object','properties':{'v':{'type':'integer','multipleOf':2}},'required':['v']}}}")
                                  :package package)))
       (ok (eq :accepted (%verdict class (%json* "{'v':2}"))))
       (ok (eq :rejected (%verdict class (%json* "{'v':3}"))))
       (ok (eq :rejected (%verdict class (%ht))))))))

(deftest alias-of-the-root
  (%call-with-package
   (lambda (package)
     (let ((class (compile-schema (%json* "{'type':'object','$defs':{'self':{'$ref':'#'}},
  'properties':{'next':{'$ref':'#/$defs/self'},'n':{'type':'integer'}}}")
                                  :name "doc" :package package)))
       (ok (eq class (find-class (find-symbol "SELF" package))))
       (ok (eq :accepted (%verdict class (%json* "{'next':{'n':1}}"))))
       (ok (eq :rejected (%verdict class (%json* "{'next':{'n':'x'}}"))))))))

(deftest recursive-array-definition-keeps-its-classes
  (%call-with-package
   (lambda (package)
     (compile-schema (%json* "{'type':'object','properties':{'nodes':{'$ref':'#/$defs/nodes'}},
  '$defs':{'nodes':{'type':'array','items':{'type':'object','properties':{
    'kids':{'$ref':'#/$defs/nodes'},'n':{'type':'integer'}}}}}}")
                     :name "doc" :package package)
     (let* ((doc (schema-protocol:parse (find-symbol "DOC" package)
                                        (%json* "{'nodes':[{'n':1,'kids':[{'n':2}]}]}")))
            (node (elt (%slot doc "NODES") 0)))
       (ok (eql 1 (%slot node "N")))
       (ok (eql 2 (%slot (elt (%slot node "KIDS") 0) "N")))))))

(deftest reference-with-keywords-beside-it
  ;; from 2019-09 on the keywords beside $ref apply too: no plain alias
  (%call-with-package
   (lambda (package)
     (compile-schema (%json* "{'type':'object','$defs':{
  'box':{'type':'object','properties':{'v':{'type':'integer'}},'required':['v']},
  'more':{'$ref':'#/$defs/box','required':['w']},
  'low':{'$ref':'#/$defs/int','maximum':9},
  'int':{'type':'integer','minimum':3},
  'holder':{'type':'object','properties':{'n':{'$ref':'#/$defs/low','minimum':1}}}}}")
                     :name "doc" :package package)
     (flet ((verdict (name doc) (%verdict (find-symbol name package) (%json* doc))))
       (ok (eq :accepted (verdict "MORE" "{'v':1,'w':2}")))
       (ok (eq :rejected (verdict "MORE" "{'v':1}")))
       (ok (eq :rejected (verdict "MORE" "{'w':1}")))
       (ok (eq :accepted (verdict "BOX" "{'v':1}")))
       (ok (eq :accepted (verdict "HOLDER" "{'n':3}")))
       (ok (eq :rejected (verdict "HOLDER" "{'n':2}")))
       (ok (eq :rejected (verdict "HOLDER" "{'n':10}")))))))

;;; #61: a keyword is left to the slot or class only where that one checks it.

(defun %check-entries (name draft entry good bad)
  "ENTRY as a definition and inline accepts the documents GOOD and refuses BAD.
   ~A in ENTRY is the definitions keyword; its int is an integer from 3 up."
  (dolist (defs '("$defs" "definitions"))
    (testing (format nil "~A in ~A" name defs)
      (flet ((verdicts (doc)
               (remove-duplicates
                (%reference-verdicts (%json* (cl-ppcre:regex-replace-all "~A" entry (list defs)))
                                     (%json* doc) :draft draft :defs defs))))
        (dolist (doc good)
          (ok (equal '(:accepted) (verdicts doc)) (format nil "~A accepts ~A" name doc)))
        (dolist (doc bad)
          (ok (equal '(:rejected) (verdicts doc)) (format nil "~A refuses ~A" name doc)))))))

(defparameter *container-entries*
  '(("required" nil "{'type':'object','required':['a']}" ("{'a':1}") ("{}" "{'b':1}"))
    ("required-undescribed" nil "{'type':'object','properties':{'b':{'type':'integer'}},'required':['a','b']}"
     ("{'a':1,'b':1}") ("{'b':1}" "{'a':1}"))
    ("required-untyped" nil "{'required':['a']}" ("{'a':1}") ("{}"))
    ("properties-untyped" nil "{'properties':{'a':{'type':'integer'}}}" ("{'a':1}" "{}") ("{'a':'x'}"))
    ("properties-required-untyped" nil "{'properties':{'a':{'type':'integer'}},'required':['a']}"
     ("{'a':1}") ("{}" "{'a':'x'}"))
    ("anyOf-required" nil "{'anyOf':[{'required':['a']},{'required':['b']}]}" ("{'a':1}" "{'b':1}") ("{}"))
    ("closed" nil "{'type':'object','additionalProperties':false}" ("{}") ("{'a':1}"))
    ("closed-untyped" nil "{'additionalProperties':false}" ("{}") ("{'a':1}"))
    ("items-untyped" nil "{'items':{'type':'integer'}}" ("[1]" "[]" "'x'") ("['x']"))
    ("items-false" nil "{'type':'array','items':false}" ("[]") ("[1]" "3"))
    ("items-true" nil "{'type':'array','items':true}" ("[]" "[1]") ("3"))
    ("items-of-required" nil "{'type':'array','items':{'type':'object','required':['a']}}"
     ("[{'a':1}]") ("[{}]"))))

(deftest-parametrize container-keywords
    ((name draft entry good bad) :ids (mapcar #'first *container-entries*)
     :rows *container-entries*)
  (%check-entries name draft entry good bad))

(deftest root-required-without-properties
  (%call-with-package
   (lambda (package)
     (let ((class (compile-schema (%json* "{'type':'object','required':['x']}")
                                  :name "doc" :package package)))
       (ok (eq :accepted (%verdict class (%json* "{'x':1}"))))
       (ok (eq :rejected (%verdict class (%json* "{}"))))))))

(defparameter *literal-entries*
  '(("const-string" nil "{'const':'x'}" ("'x'") ("'X'" "null" "[]"))
    ("enum-string" nil "{'enum':['x','y']}" ("'x'" "'y'") ("'X'" "'z'"))
    ("enum-false" nil "{'enum':[false]}" ("false") ("true" "null" "'nil'" "0" "[]"))
    ("enum-names-of-literals" nil "{'enum':['null','t','nil']}" ("'null'" "'t'" "'nil'") ("null" "true" "false"))
    ("enum-literals" nil "{'enum':['a',null,true]}" ("'a'" "null" "true") ("false" "'null'" "'t'"))
    ("const-null-name" nil "{'const':null}" ("null") ("'null'"))
    ("const-false-name" nil "{'const':false}" ("false") ("'nil'"))
    ("const-true-name" nil "{'const':true}" ("true") ("'t'"))
    ("const-number" nil "{'const':1}" ("1" "1.0") ("2" "'1'" "true"))
    ("enum-number" nil "{'enum':[1,2.5]}" ("1" "1.0" "2.5") ("2"))
    ("const-array" nil "{'const':[1,{'a':2}]}" ("[1,{'a':2}]") ("[1]" "[1,{'a':3}]"))
    ("const-object" nil "{'const':{'a':1}}" ("{'a':1}") ("{'a':2}" "{}"))
    ("enum-mixed" nil "{'enum':[[1],{'a':1},'x']}" ("[1]" "{'a':1}" "'x'") ("[2]" "{'a':2}" "'X'"))
    ("const-of-another-type" nil "{'type':'integer','const':'x'}" () ("'x'" "1"))
    ("enum-partly-of-the-type" nil "{'type':'string','enum':[1,'a']}" ("'a'") ("1" "'b'"))
    ("enum-nullable" nil "{'type':['string','null'],'enum':['a',null]}" ("'a'" "null") ("'b'"))
    ("const-and-enum" nil "{'const':'a','enum':['b','a']}" ("'a'") ("'b'"))
    ("const-outside-enum" nil "{'const':'a','enum':['b']}" () ("'a'" "'b'"))
    ("const-beside-anyOf" nil "{'const':'x','anyOf':[{'type':'integer'}]}" () ("'x'" "1"))
    ("enum-in-items" nil "{'type':'array','items':{'enum':['x',1]}}" ("['x',1]") ("['X']" "[2]"))
    ("enum-in-anyOf" nil "{'anyOf':[{'enum':[false]},{'enum':[[1]]}]}" ("false" "[1]") ("true" "[]"))
    ("enum-of-objects" nil "{'type':'object','properties':{'a':{'type':'integer'}},'enum':[{'a':1}]}"
     ("{'a':1}") ("{'a':2}" "{}"))
    ("const-of-objects" nil "{'type':'object','const':{'a':1}}" ("{'a':1}") ("{'a':2}" "{}"))))

(deftest-parametrize const-and-enum
    ((name draft entry good bad) :ids (mapcar #'first *literal-entries*)
     :rows *literal-entries*)
  (%check-entries name draft entry good bad))

(deftest union-with-numeric-tags
  (%call-with-package
   (lambda (package)
     (let ((class (compile-schema (%json* "{'oneOf':[
  {'title':'one','type':'object','properties':{'k':{'const':1},'a':{'type':'string'}},'required':['k','a']},
  {'title':'two','type':'object','properties':{'k':{'enum':[2,3]},'b':{'type':'string'}},'required':['k','b']}],
  'discriminator':{'propertyName':'k'}}")
                                  :name "doc" :package package)))
       (dolist (doc '("{'k':1,'a':'x'}" "{'k':2,'b':'x'}" "{'k':3,'b':'x'}"))
         (ok (eq :accepted (%verdict class (%json* doc))) doc))
       (dolist (doc '("{'k':2,'a':'x'}" "{'k':1,'b':'x'}" "{'k':4,'a':'x','b':'x'}"))
         (ok (eq :rejected (%verdict class (%json* doc))) doc))))))

(defparameter *option-entries*
  ;; a slot option checks strings, arrays and numbers alike, and what is in an array
  '(("minLength-untyped" nil "{'minLength':2}" ("'ab'" "[1]" "false" "{}") ("'a'"))
    ("maxLength-untyped" nil "{'maxLength':1}" ("'a'" "[1,2]") ("'ab'"))
    ("minItems-untyped" nil "{'minItems':2}" ("[1,2]" "'a'" "false") ("[1]"))
    ("maxItems-untyped" nil "{'maxItems':1}" ("[1]" "'ab'") ("[1,2]"))
    ("lengths-of-two-types" nil "{'type':['string','array'],'minLength':1,'minItems':2}"
     ("'a'" "[1,2]") ("''" "[1]"))
    ("length-or-boolean" nil "{'type':['string','boolean'],'minLength':1}" ("'a'" "false" "true") ("''"))
    ("nullable-length" nil "{'type':['string','null'],'minLength':1}" ("'a'" "null") ("''"))
    ("minimum-of-an-array" nil "{'type':'array','items':{'type':'integer'},'minimum':5}" ("[1]") ("5"))
    ("minimum-or-array" nil "{'type':['integer','array'],'items':{'type':'integer'},'minimum':5}"
     ("[1]" "5") ("4"))
    ("minimum-untyped" nil "{'minimum':5}" ("5" "'a'" "[1]") ("4"))
    ("minimum-beside-anyOf" nil "{'minimum':5,'anyOf':[{'type':'integer'},{'type':'array','items':{'type':'integer'}}]}"
     ("5" "[1]") ("4" "['x']"))
    ("pattern-of-an-array" nil "{'type':'array','items':{'type':'string'},'pattern':'^a'}" ("['b']") ("'a'"))
    ("pattern-untyped" nil "{'pattern':'^a'}" ("'ab'" "['b']" "3") ("'b'"))
    ("format-of-an-array" nil "{'type':'array','items':{'type':'string'},'format':'email'}" ("['b']") ())
    ("fractional-bounds" nil "{'type':'integer','minimum':1.5,'maximum':3.5}" ("2" "3") ("1" "4"))
    ("draft-07-beside-ref" :draft-07 "{'type':'object','properties':{'n':{'$ref':'#/~A/int','minimum':5}}}"
     ("{'n':3}") ("{'n':1}"))))

(deftest-parametrize slot-options
    ((name draft entry good bad) :ids (mapcar #'first *option-entries*)
     :rows *option-entries*)
  (%check-entries name draft entry good bad))

(deftest union-variant-through-an-alias
  (%call-with-package
   (lambda (package)
     (compile-schema (%json* "{'type':'object','$defs':{
  'kitty':{'$ref':'#/$defs/cat'},
  'cat':{'type':'object','properties':{'k':{'const':'cat'},'n':{'type':'integer'}},'required':['k','n']},
  'dog':{'type':'object','properties':{'k':{'const':'dog'}},'required':['k']},
  'pet':{'oneOf':[{'$ref':'#/$defs/kitty'},{'$ref':'#/$defs/dog'}],'discriminator':{'propertyName':'k'}},
  'animal':{'$ref':'#/$defs/pet'},
  'holder':{'type':'object','properties':{'a':{'$ref':'#/$defs/animal'}}}}}")
                     :name "doc" :package package)
     (let ((held (schema-protocol:parse (find-symbol "HOLDER" package) (%json* "{'a':{'k':'cat','n':1}}"))))
       (ok (typep (%slot held "A") (find-symbol "CAT" package)))
       (ok (typep (%slot held "A") (find-symbol "PET" package))))
     (ok (typep (schema-protocol:parse (find-symbol "ANIMAL" package) (%json* "{'k':'dog'}"))
                (find-symbol "DOG" package)))
     (ok (signals (schema-protocol:parse (find-symbol "ANIMAL" package) (%json* "{'k':'cat'}"))
                  'schema-protocol:schema-validation-error)))))

;;; #58: the keywords beside a union's oneOf + discriminator are checked for a value
;;; parsed as the union, and not for a variant parsed on its own.

(defun %pet-union (keywords)
  "A union of cat and dog by the property k, with KEYWORDS (JSON text) beside it."
  (let ((union (%json* keywords)))
    (setf (gethash "discriminator" union) (%ht "propertyName" "k"))
    union))

(defun %pet-document (defs id document &rest entries)
  "DOCUMENT with the variants cat and dog and ENTRIES (name schema …) as its
definitions."
  (flet ((variant (tag)
           (%ht "type" "object"
                "properties" (%ht "k" (%ht "const" tag) "n" (%ht "type" "integer"))
                "required" (vector "k"))))
    (setf (gethash defs document)
          (apply #'%ht "cat" (variant "cat") "dog" (variant "dog") entries))
    (when id (setf (gethash "$id" document) id))
    document))

(defun %union-verdicts (keywords doc &key draft id (defs "$defs"))
  "Verdicts on DOC parsed as the union with KEYWORDS → a list for the union, one for
its variant cat. The union: a definition, by itself, through a property, an array
item and an alias; the root, by itself and through a reference; inline in a
property. The variant: by itself and through a property, beside each of them."
  (let ((as-union '()) (as-variant '()) (held (%ht "item" doc)))
    (labels ((ref (name) (%ht "$ref" (format nil "#/~A/~A" defs name)))
             (holder (property)
               (%ht "type" "object" "properties" (%ht "item" property)))
             (pets ()
               (let ((union (%pet-union keywords)))
                 (setf (gethash "oneOf" union) (vector (ref "cat") (ref "dog")))
                 union))
             (check (document unions)
               (%call-with-package
                (lambda (package)
                  (compile-schema document :name "doc" :package package :draft draft)
                  (flet ((verdict (name value)
                           (%verdict (find-class (find-symbol name package)) value)))
                    (loop for (name value) in unions
                          do (push (verdict name value) as-union))
                    (push (verdict "CAT" doc) as-variant)
                    (push (verdict "CAT-HOLDER" held) as-variant))))))
      (check (%pet-document defs id (holder (ref "box"))
                            "box" (pets)
                            "holder" (holder (ref "box"))
                            "alias" (ref "box")
                            "by-alias" (holder (ref "alias"))
                            "many" (holder (%ht "type" "array" "items" (ref "box")))
                            "cat-holder" (holder (ref "cat")))
             `(("BOX" ,doc) ("DOC" ,held) ("HOLDER" ,held) ("ALIAS" ,doc)
               ("BY-ALIAS" ,held) ("MANY" ,(%ht "item" (vector doc)))))
      (check (%pet-document defs id (pets)
                            "holder" (holder (%ht "$ref" "#"))
                            "cat-holder" (holder (ref "cat")))
             `(("DOC" ,doc) ("HOLDER" ,held)))
      (check (%pet-document defs id (%ht "type" "object")
                            "inline" (holder (pets))
                            "cat-holder" (holder (ref "cat")))
             `(("INLINE" ,held))))
    (list (nreverse as-union) (nreverse as-variant))))

(defparameter *union-keywords*
  ;; keyword, draft, the keywords beside oneOf, a document they accept, one they reject
  '(("not" :2020-12 "{'not':{'required':['bad']}}"
     "{'k':'cat','n':1}" "{'k':'cat','bad':1}")
    ("not, draft-07" :draft-07 "{'not':{'required':['bad']}}"
     "{'k':'cat','n':1}" "{'k':'cat','bad':1}")
    ("required" :2020-12 "{'type':'object','required':['n']}"
     "{'k':'cat','n':1}" "{'k':'cat'}")
    ("minProperties" :2020-12 "{'minProperties':2}"
     "{'k':'cat','n':1}" "{'k':'cat'}")
    ("allOf" :2020-12 "{'allOf':[{'properties':{'n':{'maximum':5}}}]}"
     "{'k':'cat','n':5}" "{'k':'cat','n':6}")
    ("if/then" :2020-12
     "{'if':{'properties':{'k':{'const':'cat'}}},'then':{'required':['n']}}"
     "{'k':'cat','n':1}" "{'k':'cat'}")))

(deftest-parametrize union-keywords
    ((keyword draft keywords good bad) :ids (mapcar #'first *union-keywords*)
     :rows *union-keywords*)
  (dolist (defs '("$defs" "definitions"))
    (dolist (id '(nil "https://example.com/defs58.json"))
      (testing (format nil "~A in ~A~@[, $id ~A~]" keyword defs id)
        (flet ((verdicts (doc)
                 (%union-verdicts keywords (%json* doc) :draft draft :id id :defs defs))
               (all (n verdict) (make-list n :initial-element verdict)))
          (ok (equal (list (all 9 :accepted) (all 6 :accepted)) (verdicts good)))
          (ok (equal (list (all 9 :rejected) (all 6 :accepted)) (verdicts bad))))))))

(deftest union-keywords-of-an-instance
  (%call-with-package
   (lambda (package)
     (let ((union (%pet-union "{'not':{'required':['bad']}}")))
       (setf (gethash "oneOf" union) (%json* "[{'$ref':'#/$defs/cat'},{'$ref':'#/$defs/dog'}]"))
       (compile-schema (%pet-document "$defs" nil union) :name "pet" :package package))
     (let* ((cat (find-class (find-symbol "CAT" package)))
            (pet (find-class (find-symbol "PET" package)))
            (bad (schema-protocol:parse cat (%json* "{'k':'cat','bad':1}"))))
       (ok (schema-protocol:validp cat bad))
       (ok (signals (schema-protocol:validate pet bad) 'json-schema-validation-error))))))

(deftest variant-of-two-unions
  (%call-with-package
   (lambda (package)
     (compile-schema (%json* "{'type':'object','$defs':{
  'cat':{'type':'object','properties':{'k':{'const':'cat'}},'required':['k']},
  'any':{'oneOf':[{'$ref':'#/$defs/cat'}],'discriminator':{'propertyName':'k'}},
  'good':{'oneOf':[{'$ref':'#/$defs/cat'}],'discriminator':{'propertyName':'k'},
          'not':{'required':['bad']}}}}")
                     :name "doc" :package package)
     (flet ((verdict (name)
              (%verdict (find-class (find-symbol name package)) (%json* "{'k':'cat','bad':1}"))))
       (ok (equal '(:accepted :rejected :accepted)
                  (mapcar #'verdict '("ANY" "GOOD" "CAT"))))))))

;;; #64: the properties beside a union's oneOf, with their bounds and required, are
;;; checked for a value parsed as the union, not for a variant parsed on its own.

(defparameter *union-properties*
  ;; what, draft, the keywords beside oneOf, a document they accept, one they reject
  '(("required" :2020-12 "{'required':['m'],'properties':{'m':{'type':'integer'}}}"
     "{'k':'cat','m':1}" "{'k':'cat'}")
    ("maximum" :2020-12 "{'properties':{'m':{'type':'integer','maximum':5}}}"
     "{'k':'cat','m':5}" "{'k':'cat','m':9}")
    ("maximum, draft-07" :draft-07 "{'properties':{'m':{'type':'integer','maximum':5}}}"
     "{'k':'cat','m':5}" "{'k':'cat','m':9}")
    ("type" :2020-12 "{'properties':{'m':{'type':'integer'}}}"
     "{'k':'cat','m':1}" "{'k':'cat','m':'x'}")
    ("minLength" :2020-12 "{'properties':{'m':{'type':'string','minLength':2}}}"
     "{'k':'cat','m':'ab'}" "{'k':'cat','m':'a'}")
    ("pattern" :2020-12 "{'properties':{'m':{'type':'string','pattern':'^a'}}}"
     "{'k':'cat','m':'ab'}" "{'k':'cat','m':'b'}")
    ("enum" :2020-12 "{'properties':{'m':{'enum':['a','b']}}}"
     "{'k':'cat','m':'a'}" "{'k':'cat','m':'c'}")
    ("maxItems" :2020-12
     "{'properties':{'m':{'type':'array','items':{'type':'integer'},'maxItems':1}}}"
     "{'k':'cat','m':[1]}" "{'k':'cat','m':[1,2]}")
    ("object" :2020-12
     "{'properties':{'m':{'type':'object','properties':{'a':{'type':'integer'}},'required':['a']}}}"
     "{'k':'cat','m':{'a':1}}" "{'k':'cat','m':{}}")
    ("a property of the variant" :2020-12 "{'required':['n'],'properties':{'n':{'maximum':5}}}"
     "{'k':'cat','n':5}" "{'k':'cat','n':9}")
    ("additionalProperties" :2020-12
     "{'properties':{'k':true,'n':true},'additionalProperties':false}"
     "{'k':'cat','n':1}" "{'k':'cat','m':1}")))

(deftest-parametrize union-properties
    ((what draft keywords good bad) :ids (mapcar #'first *union-properties*)
     :rows *union-properties*)
  (dolist (defs '("$defs" "definitions"))
    (testing (format nil "~A in ~A" what defs)
      (flet ((verdicts (doc)
               (%union-verdicts keywords (%json* doc) :draft draft :defs defs))
             (all (n verdict) (make-list n :initial-element verdict)))
        (ok (equal (list (all 9 :accepted) (all 6 :accepted)) (verdicts good)))
        (ok (equal (list (all 9 :rejected) (all 6 :accepted)) (verdicts bad)))))))

(deftest union-with-additional-properties-false
  ;; alone, without properties: it takes no property, not even the tag
  (ok (equal '((:rejected) (:accepted))
             (mapcar #'remove-duplicates
                     (%union-verdicts "{'additionalProperties':false}"
                                      (%json* "{'k':'cat'}"))))))

(defun %call-with-owned-pets (function)
  "Call FUNCTION with a function from a class name to the class, and the document they
come from: pet, a union with a property that its variants do not describe, one of them
closed; part, a union with a variant that does not describe the tag."
  (%call-with-package
   (lambda (package)
     (let ((document (%json* "{'type':'object','properties':{'item':{'$ref':'#/$defs/pet'}},'$defs':{
  'pet':{'oneOf':[{'$ref':'#/$defs/cat'},{'$ref':'#/$defs/fish'}],
         'discriminator':{'propertyName':'k'},
         'required':['owner'],'properties':{'owner':{'$ref':'#/$defs/person'}}},
  'part':{'oneOf':[{'$ref':'#/$defs/thing'}],'discriminator':{'propertyName':'k'}},
  'person':{'type':'object','properties':{'name':{'type':'string'}},'required':['name']},
  'cat':{'type':'object','properties':{'k':{'const':'cat'}},'required':['k']},
  'fish':{'type':'object','properties':{'k':{'const':'fish'}},'required':['k'],
          'additionalProperties':false},
  'thing':{'type':'object','properties':{'n':{'type':'integer'}}}}}")))
       (compile-schema document :name "doc" :package package)
       (funcall function
                (lambda (name) (find-class (find-symbol name package)))
                document)))))

(deftest union-property-has-a-shared-accessor
  (%call-with-owned-pets
   (lambda (class document)
     (declare (ignore document))
     (let* ((pet (schema-protocol:parse (funcall class "PET")
                                        (%json* "{'k':'cat','owner':{'name':'Ada'}}")))
            (package (symbol-package (class-name (class-of pet))))
            (owner (funcall (find-symbol "OWNER" package) pet)))
       (ok (typep pet (funcall class "CAT")))
       (ok (typep owner (funcall class "PERSON")))
       (ok (equal "Ada" (funcall (find-symbol "NAME" package) owner)))))))

(deftest variant-on-its-own
  (%call-with-owned-pets
   (lambda (class document)
     (declare (ignore document))
     (flet ((verdict (name doc) (%verdict (funcall class name) (%json* doc))))
       (ok (eq :accepted (verdict "CAT" "{'k':'cat','owner':5}")))
       (ok (eq :accepted (verdict "FISH" "{'k':'fish'}")))
       (testing "a closed variant does not know the union's property"
         (ok (eq :rejected (verdict "FISH" "{'k':'fish','owner':{'name':'Ada'}}"))))
       (testing "nor does a variant need the tag it does not describe"
         (ok (eq :accepted (verdict "THING" "{'n':1}"))))
       (testing "the union needs it"
         (ok (eq :rejected (verdict "PART" "{'n':1}"))))))))

(deftest closed-variant-of-two-unions
  (%call-with-package
   (lambda (package)
     (compile-schema (%json* "{'type':'object','$defs':{
  'one':{'oneOf':[{'$ref':'#/$defs/fish'}],'discriminator':{'propertyName':'k'},
         'properties':{'m':{'type':'integer'}}},
  'two':{'oneOf':[{'$ref':'#/$defs/fish'}],'discriminator':{'propertyName':'k'}},
  'fish':{'type':'object','properties':{'k':{'const':'fish'}},'additionalProperties':false}}}")
                     :name "doc" :package package)
     (flet ((verdict (doc) (%verdict (find-class (find-symbol "FISH" package)) (%json* doc))))
       (ok (eq :accepted (verdict "{'k':'fish'}")))
       (ok (eq :rejected (verdict "{'k':'fish','m':1}")))))))

(deftest emit-union-properties
  (%call-with-owned-pets
   (lambda (class document)
     (dolist (draft '(:draft-07 :2020-12))
       (let ((emitted (normalize-json (emit (funcall class "DOC") :draft draft))))
         (ok (valid-instance-p (%meta-validator draft) emitted))
         (ok (null (%same-verdicts
                    document emitted
                    (mapcar #'%json*
                            '("{'item':{'k':'cat','owner':{'name':'Ada'}}}"
                              "{'item':{'k':'cat','owner':{}}}"
                              "{'item':{'k':'cat'}}"
                              "{'item':{'k':'fish','owner':{'name':'Ada'}}}"))))))
       (let ((cat (normalize-json (emit (funcall class "CAT") :draft draft))))
         (ok (not (nth-value 1 (gethash "owner" (gethash "properties" cat))))))))))

(deftest emit-inline-union-mapping
  (%call-with-package
   (lambda (package)
     (let* ((class (compile-schema (%json* "{'type':'object','properties':{'pet':{
  'oneOf':[{'$ref':'#/$defs/Cat'}],
  'discriminator':{'propertyName':'k','mapping':{'cat':'#/$defs/Cat'}},
  'properties':{'m':{'type':'integer'}}}},
  '$defs':{'Cat':{'type':'object','properties':{'k':{'const':'cat'}}}}}")
                                   :name "doc" :package package))
            (pet (gethash "pet" (gethash "properties" (emit class :draft :2020-12)))))
       (ok (equal "#/$defs/cat" (gethash "$ref" (aref (gethash "oneOf" pet) 0))))
       (ok (equal "#/$defs/cat"
                  (gethash "cat" (gethash "mapping" (gethash "discriminator" pet)))))))))

(deftest emit-reference-to-a-value-definition
  ;; emit of a class with such references accepts what the source does
  (let* ((src (%json* "{'type':'object','title':'emit57','$defs':{
  'emit57-even':{'type':'integer','multipleOf':2},
  'emit57-alias':{'$ref':'#/$defs/emit57-even'},
  'emit57-list':{'type':'array','items':{'$ref':'#/$defs/emit57-alias'},'maxItems':2}},
  'properties':{'a':{'$ref':'#/$defs/emit57-even'},'b':{'$ref':'#/$defs/emit57-alias'},
                'c':{'type':'array','items':{'$ref':'#/$defs/emit57-even'}},'d':{'$ref':'#/$defs/emit57-list'}}}"))
         (class (compile-schema src))
         (docs (mapcar #'%json* '("{'a':2}" "{'a':3}" "{'a':'x'}" "{'b':2}" "{'b':3}" "{'c':[2]}" "{'c':[3]}"
                                  "{'d':[2]}" "{'d':[3]}" "{'d':[2,2,2]}"))))
    (dolist (draft '(:draft-07 :2020-12))
      (let ((emitted (normalize-json (emit class :draft draft))))
        (ok (valid-instance-p (%meta-validator draft) emitted))
        (ok (null (%same-verdicts src emitted docs)))))))

(deftest recompiled-class-drops-its-validator
  ;; the same document ($id) again without the keyword: the old check is gone
  (%call-with-package
   (lambda (package)
     (flet ((box (extra)
              (compile-schema (%json* (format nil "{'$id':'https://example.com/again55.json','$defs':{'box':{'type':'object','properties':{'v':{'type':'integer'~A}}}}}" extra))
                              :name "doc" :package package)
              (find-class (find-symbol "BOX" package))))
       (ok (eq :rejected (%verdict (box ",'multipleOf':2") (%json* "{'v':3}"))))
       (ok (eq :accepted (%verdict (box "") (%json* "{'v':3}"))))))))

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

;;; #65: JSON text is decoded; what is no schema is refused

(deftest compile-schema-from-json-text
  (%call-with-package
   (lambda (package)
     (let ((class (compile-schema (substitute #\" #\' "{'type':'object','required':['n'],
  'properties':{'n':{'type':'integer','multipleOf':2}}}")
                                  :name "doc" :package package)))
       (ok (eq :accepted (%verdict class (%json* "{'n':2}"))))
       (ok (eq :rejected (%verdict class (%json* "{'n':3}"))))
       (ok (eq :rejected (%verdict class (%json* "{}"))))))))

(deftest-parametrize source-that-is-no-schema
    ((what source) :ids '("no JSON" "empty text" "a number" "an array" "a string" "a list")
     :rows '(("no JSON" "{nope") ("empty text" "") ("a number" "1") ("an array" "[1]")
             ("a string" "\"object\"") ("a list" (1 2))))
  (testing what
    (%call-with-package
     (lambda (package)
       (ok (signals (compile-schema source :name "doc" :package package) 'json-schema-error))))
    (ok (signals (compile-validator source) 'json-schema-error))))

(deftest compile-schema-of-false-text
  (%call-with-package
   (lambda (package)
     (ok (signals (compile-schema "false" :name "doc" :package package) 'json-schema-error)))))

;;; #66: a name from the document is never a symbol of COMMON-LISP

(defun %call-with-cl-package (function)
  (%call-with-package
   (lambda (package)
     (use-package '#:common-lisp package)
     (funcall function package))))

(defparameter *cl-names*
  '(("a function" "LOG" "{'type':'object','properties':{'log':{'type':'integer'}}}")
    ("a macro" "LOOP" "{'type':'object','properties':{'loop':{'type':'integer'}}}")
    ("a type" "NUMBER" "{'type':'object','properties':{'number':{'type':'integer'}}}")
    ("a constant" "T" "{'type':'object','properties':{'t':{'type':'integer'}}}")
    ("a definition" "LIST" "{'type':'object','$defs':{'list':{'type':'object'}}}")
    ("a title" "FUNCTION" "{'type':'object','title':'function'}")
    ("a tag" "CLASS" "{'discriminator':{'propertyName':'class'},'oneOf':[
  {'title':'a','type':'object','properties':{'class':{'const':'a'}}}]}")))

(deftest-parametrize name-of-a-cl-symbol
    ((what name text) :ids (mapcar #'first *cl-names*) :rows *cl-names*)
  (testing what
    (%call-with-cl-package
     (lambda (package)
       (let ((condition (handler-case (compile-schema (%json* text) :package package)
                          (json-schema-error (c) c))))
         (ok (typep condition 'json-schema-error))
         (ok (search (string-downcase name) (princ-to-string condition)))
         (ok (search ":PACKAGE" (princ-to-string condition))))))
    (testing "restart continue shadows it"
      (%call-with-cl-package
       (lambda (package)
         (ok (typep (handler-bind ((json-schema-error #'continue))
                      (compile-schema (%json* text) :package package))
                    'schema-protocol:schema-class))
         (ok (eq package (symbol-package (find-symbol name package)))))))
    (testing "a package that uses nothing"
      (%call-with-package
       (lambda (package)
         (ok (compile-schema (%json* text) :package package)))))))

(deftest cl-package-with-other-names
  (%call-with-cl-package
   (lambda (package)
     (let ((class (compile-schema (%json* "{'type':'object','properties':{'size':{'type':'integer'}}}")
                                  :name "doc" :package package)))
       (ok (eql 3 (funcall (find-symbol "SIZE" package)
                           (schema-protocol:parse class (%json* "{'size':3}")))))))))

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

(deftest emit-const-false
  ;; #60: false is NIL in Lisp, and still a value of const
  (%call-with-package
   (lambda (package)
     (let* ((class (compile-schema
                    (%json* "{'type':'object','properties':{'f':{'const':false},'l':{'type':'array','items':{'const':false}}}}")
                    :name "doc" :package package))
            (props (gethash "properties" (normalize-json (emit class :draft :2020-12)))))
       (ok (equal '(nil t) (multiple-value-list (gethash "const" (gethash "f" props)))))
       (ok (equal '(nil t) (multiple-value-list
                            (gethash "const" (gethash "items" (gethash "l" props))))))))))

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
