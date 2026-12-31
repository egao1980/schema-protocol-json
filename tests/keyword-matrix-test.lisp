(in-package #:schema-protocol-json/tests)

;;; #61: every validation keyword in every position, with and without a type. A
;;; keyword is checked by the slot type, a slot option, the class or the validator;
;;; one that nobody checks accepts its bad value here.

(defparameter *matrix-keywords*
  ;; keyword, type, keywords (JSON members), value it accepts, value it rejects, drafts
  ;; (NIL: both). The bad value has the type: only the keyword rejects it.
  '(("type" nil "'type':'integer'" "1" "'a'")
    ("type-list" nil "'type':['integer','null']" "null" "'a'")
    ("enum" "string" "'enum':['a','b']" "'a'" "'c'")
    ("enum-case" "string" "'enum':['a','b']" "'b'" "'B'")
    ("enum-false" "boolean" "'enum':[false]" "false" "true")
    ("enum-number" "number" "'enum':[1,2.5]" "2.5" "2")
    ("enum-object" "object" "'enum':[{'a':1}]" "{'a':1}" "{'a':2}")
    ("const" "string" "'const':'a'" "'a'" "'A'")
    ("const-array" "array" "'const':[1]" "[1]" "[2]")
    ("const-object" "object" "'const':{'a':1}" "{'a':1}" "{}")
    ("multipleOf" "integer" "'multipleOf':2" "4" "3")
    ("minimum" "integer" "'minimum':2" "2" "1")
    ("minimum-fraction" "number" "'minimum':1.5" "1.5" "1")
    ("maximum" "integer" "'maximum':2" "2" "3")
    ("exclusiveMinimum" "integer" "'exclusiveMinimum':2" "3" "2")
    ("exclusiveMaximum" "number" "'exclusiveMaximum':2" "1" "2")
    ("minLength" "string" "'minLength':2" "'ab'" "'a'")
    ("maxLength" "string" "'maxLength':1" "'a'" "'ab'")
    ("pattern" "string" "'pattern':'^a'" "'ab'" "'b'")
    ("minItems" "array" "'minItems':1" "[1]" "[]")
    ("maxItems" "array" "'maxItems':1" "[1]" "[1,2]")
    ("uniqueItems" "array" "'uniqueItems':true" "[1,2]" "[1,1]")
    ("items" "array" "'items':{'type':'integer'}" "[1]" "['a']")
    ("items-false" "array" "'items':false" "[]" "[1]")
    ("items-keyword" "array" "'items':{'type':'string','minLength':2}" "['ab']" "['a']")
    ("items-tuple" "array" "'items':[{'type':'integer'}]" "[1,'a']" "['a']" (:draft-07))
    ("additionalItems" "array" "'items':[true],'additionalItems':false" "[1]" "[1,2]" (:draft-07))
    ("prefixItems" "array" "'prefixItems':[{'type':'integer'}]" "[1,'a']" "['a']" (:2020-12))
    ("unevaluatedItems" "array" "'prefixItems':[true],'unevaluatedItems':false" "[1]" "[1,2]" (:2020-12))
    ("contains" "array" "'contains':{'const':1}" "[2,1]" "[2]")
    ("minContains" "array" "'contains':{'const':1},'minContains':2" "[1,1]" "[1]" (:2020-12))
    ("maxContains" "array" "'contains':{'const':1},'maxContains':1" "[1]" "[1,1]" (:2020-12))
    ("required" "object" "'required':['a']" "{'a':1}" "{'b':1}")
    ("required-described" "object" "'properties':{'a':{}},'required':['a']" "{'a':1}" "{'b':1}")
    ("required-other" "object" "'properties':{'b':{}},'required':['a']" "{'a':1}" "{'b':1}")
    ("properties" "object" "'properties':{'a':{'type':'integer'}}" "{'a':1}" "{'a':'x'}")
    ("properties-false" "object" "'properties':{'a':false}" "{'b':1}" "{'a':1}")
    ("properties-keyword" "object" "'properties':{'a':{'minimum':2}}" "{'a':2}" "{'a':1}")
    ("patternProperties" "object" "'patternProperties':{'^a':{'type':'integer'}}" "{'ab':1}" "{'ab':'x'}")
    ("additionalProperties" "object" "'additionalProperties':{'type':'integer'}" "{'a':1}" "{'a':'x'}")
    ("additionalProperties-false" "object" "'additionalProperties':false" "{}" "{'a':1}")
    ("additionalProperties-properties" "object" "'properties':{'a':{}},'additionalProperties':false" "{'a':1}" "{'b':1}")
    ("additionalProperties-patternProperties" "object" "'patternProperties':{'^a':{}},'additionalProperties':false"
     "{'ab':1}" "{'b':1}")
    ("unevaluatedProperties" "object" "'properties':{'a':{}},'unevaluatedProperties':false" "{'a':1}" "{'b':1}" (:2020-12))
    ("propertyNames" "object" "'propertyNames':{'maxLength':1}" "{'a':1}" "{'ab':1}")
    ("minProperties" "object" "'minProperties':1" "{'a':1}" "{}")
    ("maxProperties" "object" "'maxProperties':1" "{'a':1}" "{'a':1,'b':1}")
    ("dependentRequired" "object" "'dependentRequired':{'a':['b']}" "{'b':1}" "{'a':1}" (:2020-12))
    ("dependentSchemas" "object" "'dependentSchemas':{'a':{'required':['b']}}" "{'b':1}" "{'a':1}" (:2020-12))
    ("dependencies" "object" "'dependencies':{'a':['b']}" "{'b':1}" "{'a':1}" (:draft-07))
    ("allOf" "integer" "'allOf':[{'minimum':2},{'maximum':4}]" "3" "5")
    ("anyOf" "integer" "'anyOf':[{'minimum':5},{'maximum':2}]" "1" "3")
    ("anyOf-objects" "object" "'anyOf':[{'required':['a']},{'required':['b']}]" "{'b':1}" "{'c':1}")
    ("oneOf" "integer" "'oneOf':[{'minimum':2},{'maximum':4}]" "1" "3")
    ("not" "integer" "'not':{'const':3}" "1" "3")
    ("if-then" "integer" "'if':{'minimum':2},'then':{'minimum':4}" "1" "3")
    ("if-else" "integer" "'if':{'minimum':2},'else':{'maximum':0}" "3" "1")
    ("$ref" nil "'$ref':'#/~A/aux'" "3" "1")
    ("$ref-object" nil "'$ref':'#/~A/closed'" "{'a':1}" "{'b':1}")
    ("$dynamicRef" "integer" "'$dynamicRef':'#/~A/aux'" "3" "1" (:2020-12))))

(defparameter *matrix-positions*
  '(:root :definition :inline :reference :items :any-of :nested))

(defparameter *matrix-pool*
  '("1" "2.5" "'a'" "'abc'" "null" "true" "false" "[]" "[1]" "['a','b']" "{}" "{'a':1}" "{'b':'x'}")
  "Values of every type: a keyword leaves the ones it is not about alone.")

(defun %matrix-schema (keywords type defs)
  "The schema with KEYWORDS (JSON members) and TYPE, if any."
  (%json* (format nil "{~@['type':'~A',~]~A}" type
                  (cl-ppcre:regex-replace-all "~A" keywords (list defs)))))

(defun %matrix-document (position schema defs)
  "The document with SCHEMA at POSITION."
  (flet ((holder (key property)
           (%ht "type" "object" "properties" (%ht key property))))
    (let ((document (ecase position
                      (:root schema)
                      ((:definition :reference)
                       (holder "p" (%ht "$ref" (format nil "#/~A/box" defs))))
                      (:inline (holder "p" schema))
                      (:items (holder "p" (%ht "type" "array" "items" schema)))
                      (:any-of (holder "p" (%ht "anyOf" (vector (%ht "const" "other") schema))))
                      (:nested (holder "q" (holder "p" schema)))))
          (table (%json* "{'aux':{'type':'integer','minimum':3},
  'closed':{'type':'object','properties':{'a':{}},'additionalProperties':false}}")))
      (when (member position '(:definition :reference))
        (setf (gethash "box" table) schema))
      (setf (gethash defs document) table)
      document)))

(defun %matrix-wrap (position value)
  "The document that has VALUE where POSITION's schema applies."
  (ecase position
    ((:root :definition) value)
    ((:inline :reference :any-of) (%ht "p" value))
    (:items (%ht "p" (vector value)))
    (:nested (%ht "q" (%ht "p" value)))))

(defun %matrix-verdicts (position keywords type draft values)
  "How the class with the schema at POSITION parses each of VALUES (JSON text), and
   what the JSON Schema validator says of the document → two lists."
  (let ((defs (if (eq draft :draft-07) "definitions" "$defs")))
    (flet ((document ()
             (%matrix-document position (%matrix-schema keywords type defs) defs)))
      (%call-with-package
       (lambda (package)
         (let* ((root (compile-schema (document) :name "doc" :package package :draft draft))
                (class (if (eq position :definition)
                           (find-class (find-symbol "BOX" package))
                           root))
                (oracle (compile-validator (document) :draft draft)))
           (values (loop for value in values
                         collect (%verdict class (%matrix-wrap position (%json* value))))
                   (loop for value in values
                         for wrapped = (%matrix-wrap (if (eq position :definition) :reference position)
                                                     (%json* value))
                         collect (if (valid-instance-p oracle wrapped) :accepted :rejected)))))))))

(defun %matrix-values (position type good bad)
  "GOOD, BAD and what of the pool POSITION can say something about."
  (flet ((object-p (text) (char= #\{ (char text 0))))
    (cond
      ;; a class parses objects only; so does the class of a definition with object
      ;; keywords and no type (#57)
      ((or (member position '(:root :definition))
           (and (eq position :reference) (null type) (object-p good)))
       (remove-if-not #'object-p (list* good bad *matrix-pool*)))
      ;; false is NIL, the empty plist: a class takes it for {} (schema-protocol)
      ((object-p good)
       (list* good bad (remove "false" *matrix-pool* :test #'string=)))
      (t (list* good bad *matrix-pool*)))))

(deftest-parametrize keyword-matrix
    ((name type keywords good bad drafts)
     :ids (mapcar #'first *matrix-keywords*)
     :rows (loop for row in *matrix-keywords*
                 collect (if (sixth row) row (append row '((:2020-12 :draft-07))))))
  (dolist (draft drafts)
    (dolist (type (if type (list type nil) '(nil)))
      (dolist (position *matrix-positions*)
        (let ((values (%matrix-values position type good bad)))
          ;; a schema for other values than objects is no class
          (when (member good values :test #'string=)
            (multiple-value-bind (got expected)
                (%matrix-verdicts position keywords type draft values)
              (ok (equal '(:accepted :rejected) (subseq expected 0 2))
                  (format nil "the values of ~A tell" name))
              (ok (equal expected got)
                  (format nil "~A ~:[without type~;of ~:*~A~], ~(~A, ~A~): ~{~A~^ ~}"
                          name type position draft
                          (loop for value in values for g in got for e in expected
                                unless (eq g e) collect value))))))))))

(deftest-parametrize emitted-keyword-matrix
    ;; the schema emitted from the class accepts the same values as its source
    ((name type keywords good bad drafts)
     :ids (mapcar #'first *matrix-keywords*)
     :rows (loop for row in *matrix-keywords*
                 collect (if (sixth row) row (append row '((:2020-12 :draft-07))))))
  (dolist (draft drafts)
    (dolist (type (if type (list type nil) '(nil)))
      (dolist (position (remove :definition *matrix-positions*))
        (let ((values (%matrix-values position type good bad))
              (defs (if (eq draft :draft-07) "definitions" "$defs")))
          (when (member good values :test #'string=)
            (flet ((document ()
                     (%matrix-document position (%matrix-schema keywords type defs) defs)))
              (%call-with-package
               (lambda (package)
                 (let* ((class (compile-schema (document) :name "doc" :package package
                                                          :draft draft))
                        (source (compile-validator (document) :draft draft))
                        (emitted (compile-validator (normalize-json (emit class :draft draft))
                                                    :draft draft)))
                   (ok (null (loop for value in values
                                   for doc = (%matrix-wrap position (%json* value))
                                   unless (eq (valid-instance-p source doc)
                                              (valid-instance-p emitted doc))
                                     collect value))
                       (format nil "~A ~:[without type~;of ~:*~A~], ~(~A, ~A~)"
                               name type position draft))))))))))))

(deftest class-of-another-type
  ;; a class parses objects: a schema that has none accepts nothing
  (flet ((verdict (schema)
           (%call-with-package
            (lambda (package)
              (%verdict (compile-schema (%json* schema) :name "doc" :package package)
                        (%json* "{}"))))))
    (ok (eq :rejected (verdict "{'type':'integer'}")))
    (ok (eq :rejected (verdict "{'type':['array','null']}")))
    (ok (eq :accepted (verdict "{'type':['object','null']}")))
    (ok (eq :accepted (verdict "{'type':'object'}")))
    (ok (eq :accepted (verdict "{}")))))
