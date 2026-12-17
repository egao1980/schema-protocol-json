(in-package #:schema-protocol-json)

;;; JSON Schema validator: draft-04, -06, -07, 2019-09, 2020-12.
;;;
;;; A schema compiles once into a graph of CNODEs (closures). Evaluation
;;; walks the instance; annotations for unevaluated* are collected only
;;; when a schema in the chain asks for them.

(defvar *max-evaluation-depth* 512
  "Nested schema evaluations allowed before JSON-SCHEMA-LIMIT-ERROR.")

(defstruct (cnode (:constructor make-cnode (&key resource location)))
  (fn nil)
  resource                              ; SCHEMA-RESOURCE (dynamic scope)
  (location "" :type string))           ; absolute location, uri#pointer

(defstruct (ann (:constructor make-ann ()))
  (props nil)                           ; EQUAL hash-table of evaluated names
  (all-props nil)
  (items 0 :type fixnum)                ; evaluated prefix length
  (all-items nil)
  (item-set nil))                       ; indexes from contains (2020-12)

(defun ann-mark-prop (ann key)
  (unless (ann-props ann)
    (setf (ann-props ann) (make-hash-table :test #'equal)))
  (setf (gethash key (ann-props ann)) t))

(defun ann-prop-p (ann key)
  (or (ann-all-props ann)
      (and (ann-props ann) (gethash key (ann-props ann)))))

(defun ann-item-p (ann index)
  (or (ann-all-items ann)
      (< index (ann-items ann))
      (member index (ann-item-set ann))))

(defun merge-ann (into from)
  (when (ann-all-props from) (setf (ann-all-props into) t))
  (when (ann-props from)
    (maphash (lambda (k v) (declare (ignore v)) (ann-mark-prop into k)) (ann-props from)))
  (when (ann-all-items from) (setf (ann-all-items into) t))
  (setf (ann-items into) (max (ann-items into) (ann-items from)))
  (dolist (i (ann-item-set from)) (pushnew i (ann-item-set into)))
  into)

(defstruct (output-unit (:conc-name unit-))
  (keyword-location "")
  (absolute-keyword-location "")
  (instance-location "")
  (error nil)
  (children nil))

(defstruct (ctx (:constructor %make-ctx))
  (verbose nil)
  (errors nil)
  (kpath nil)
  (ipath nil)
  (scope nil)                           ; dynamic scope, innermost first
  (depth 0 :type fixnum)
  (max-depth 512 :type fixnum)
  (refs nil)                            ; (cnode . instance) through $ref chains
  session)

(defstruct (session (:constructor %make-session))
  registry
  resolver
  (format-assertion nil)
  (compiled (make-hash-table :test #'eq))
  (scanners (make-hash-table :test #'equal))
  (resources (make-hash-table :test #'eq)))

(defstruct (json-schema-validator (:conc-name validator-)
                                  (:constructor %make-validator))
  root                                  ; CNODE
  document
  draft
  session
  (max-depth *max-evaluation-depth*))

;;; Evaluation helpers ------------------------------------------------------------

(defmacro with-k ((ctx token) &body body)
  `(if (ctx-verbose ,ctx)
       (progn (push ,token (ctx-kpath ,ctx))
              (multiple-value-prog1 (progn ,@body) (pop (ctx-kpath ,ctx))))
       (progn ,@body)))

(defmacro with-i ((ctx token) &body body)
  `(if (ctx-verbose ,ctx)
       (progn (push ,token (ctx-ipath ,ctx))
              (multiple-value-prog1 (progn ,@body) (pop (ctx-ipath ,ctx))))
       (progn ,@body)))

(defmacro with-ki ((ctx ktoken itoken) &body body)
  `(if (ctx-verbose ,ctx)
       (progn (push ,ktoken (ctx-kpath ,ctx))
              (push ,itoken (ctx-ipath ,ctx))
              (multiple-value-prog1 (progn ,@body)
                (pop (ctx-kpath ,ctx))
                (pop (ctx-ipath ,ctx))))
       (progn ,@body)))

(defun %push-unit (ctx abs message children)
  (push (make-output-unit
         :keyword-location (pointer-string (reverse (ctx-kpath ctx)))
         :absolute-keyword-location abs
         :instance-location (pointer-string (reverse (ctx-ipath ctx)))
         :error message
         :children children)
        (ctx-errors ctx)))

(defmacro fail (ctx abs fmt &rest args)
  "Record a failed keyword (verbose mode only) and return NIL."
  `(progn (when (ctx-verbose ,ctx)
            (%push-unit ,ctx ,abs (format nil ,fmt ,@args) nil))
          nil))

(defmacro collecting ((ctx children) form &body on-failure)
  "Evaluate FORM with a fresh error list. If FORM is false, run ON-FAILURE
   with CHILDREN bound to the collected units; value is FORM's."
  (let ((saved (gensym "SAVED")) (res (gensym "RES")))
    `(if (ctx-verbose ,ctx)
         (let ((,saved (ctx-errors ,ctx)))
           (setf (ctx-errors ,ctx) nil)
           (let* ((,res ,form)
                  (,children (nreverse (ctx-errors ,ctx))))
             (declare (ignorable ,children))
             (setf (ctx-errors ,ctx) ,saved)
             (unless ,res ,@on-failure)
             ,res))
         ,form)))

(declaim (inline sub))
(defun sub (cnode instance ctx ann)
  (funcall (the function (cnode-fn cnode)) instance ctx ann))

(defun %unit-for (ctx abs message children)
  (when (ctx-verbose ctx) (%push-unit ctx abs message children))
  nil)

;;; Compilation -----------------------------------------------------------------------

(defvar *keyword-compilers* (make-hash-table :test #'equal)
  "Keyword → function (value node info session abs) → kfn or NIL.")

(defmacro defkeyword (name (value node info session abs &optional (dialect (gensym "D")))
                      &body body)
  `(setf (gethash ,name *keyword-compilers*)
         (lambda (,value ,node ,info ,session ,abs)
           (declare (ignorable ,value ,node ,info ,session ,abs))
           (let ((,dialect (info-dialect ,info)))
             (declare (ignorable ,dialect))
             ,@body))))

(defparameter *keyword-dialects*
  '(("const" 6) ("contains" 6) ("propertyNames" 6) ("if" 7)
    ("exclusiveMinimum" 6) ("exclusiveMaximum" 6)
    ("dependentRequired" 2019) ("dependentSchemas" 2019)
    ("unevaluatedItems" 2019) ("unevaluatedProperties" 2019)
    ("$recursiveRef" 2019 2019) ("$dynamicRef" 2020) ("prefixItems" 2020))
  "Keyword → (min [max]) dialect order. Unlisted keywords exist in every dialect.")

(defun keyword-in-dialect-p (dialect kw)
  (let ((entry (assoc kw *keyword-dialects* :test #'string=))
        (o (dialect-order dialect)))
    (or (null entry)
        (and (>= o (second entry))
             (or (null (third entry)) (<= o (third entry)))))))

(defun keyword-active-p (info kw)
  (let ((vocabs (info-vocabs info))
        (dialect (info-dialect info)))
    (or (null vocabs)
        (< (dialect-order dialect) 2019)
        (if (string= kw "format")
            (intersection vocabs '("format" "format-annotation" "format-assertion")
                          :test #'string=)
            (let ((v (keyword-vocab dialect kw)))
              (or (null v) (string= v "core") (member v vocabs :test #'string=)))))))

(defun child-info (session parent-info child tokens)
  (or (and (json-object-p child) (registry-info (session-registry session) child))
      (make-node-info :resource (info-resource parent-info)
                      :pointer (concatenate 'string (info-pointer parent-info)
                                            (pointer-string tokens))
                      :dialect (info-dialect parent-info)
                      :vocabs (info-vocabs parent-info))))

(defun compile-child (session parent-info child &rest tokens)
  (compile-node session child (child-info session parent-info child tokens)))

(defun %const-cnode (value info)
  (let ((cn (make-cnode :resource (info-resource info) :location (info-location info)))
        (abs (info-location info)))
    (setf (cnode-fn cn)
          (if value
              (lambda (instance ctx ann) (declare (ignore instance ctx ann)) t)
              (lambda (instance ctx ann)
                (declare (ignore instance ann))
                (fail ctx abs "false schema allows nothing"))))
    cn))

(defun compile-node (session node info)
  (cond
    ((eq node t) (%const-cnode t info))
    ((eq node nil) (%const-cnode nil info))
    ((not (json-object-p node))
     (error 'json-schema-invalid-schema
            :schema-location (info-location info)
            :message (format nil "a schema must be an object or a boolean, got ~A"
                             (or (json-type-of node) (type-of node)))))
    (t
     (or (gethash node (session-compiled session))
         (let ((cn (make-cnode :resource (info-resource info)
                               :location (info-location info))))
           (setf (gethash node (session-compiled session)) cn
                 (gethash (info-resource info) (session-resources session)) t)
           (setf (cnode-fn cn) (build-schema-fn session node info cn))
           cn)))))

(defun %keyword-rank (kw)
  (cond ((string= kw "unevaluatedItems") 2)
        ((string= kw "unevaluatedProperties") 3)
        (t 0)))

;;; Keyword value types (#27): a value of the wrong JSON type is an invalid
;;; schema, never a keyword dropped without a word.

(defun %non-negative-integer-p (v) (and (json-integer-p v) (>= v 0)))
(defun %string-array-p (v) (and (json-array-p v) (every #'stringp v)))
(defun %schema-p (v) (or (json-object-p v) (json-bool-p v)))

(defparameter *keyword-value-types*
  (let ((table (make-hash-table :test #'equal)))
    (flet ((def (pred what &rest kws)
             (dolist (kw kws) (setf (gethash kw table) (cons pred what)))))
      (def #'%non-negative-integer-p "a non-negative integer"
           "maxLength" "minLength" "maxItems" "minItems" "maxProperties" "minProperties")
      (def (lambda (v) (and (json-number-p v) (plusp v))) "a number above 0" "multipleOf")
      (def #'json-number-p "a number" "maximum" "minimum" "exclusiveMaximum" "exclusiveMinimum")
      (def #'stringp "a string" "pattern" "format")
      (def #'json-bool-p "a boolean" "uniqueItems")
      (def #'%string-array-p "an array of strings" "required")
      (def #'json-array-p "an array" "enum" "prefixItems")
      (def (lambda (v) (and (json-array-p v) (every #'%schema-p v))) "an array of schemas"
           "allOf" "anyOf" "oneOf")
      (def (lambda (v) (or (stringp v) (%string-array-p v))) "a string or an array of strings"
           "type")
      (def #'json-object-p "an object"
           "properties" "patternProperties" "dependentSchemas" "dependencies")
      (def (lambda (v) (and (json-object-p v)
                            (loop for x being the hash-values of v always (%string-array-p x))))
           "an object of string arrays" "dependentRequired"))
    table)
  "Keyword → (predicate . description) of the values it allows.")

(defun %check-keyword-value (kw value abs)
  (let ((entry (gethash kw *keyword-value-types*)))
    (when (and entry (not (funcall (car entry) value)))
      (error 'json-schema-invalid-schema
             :schema-location abs
             :message (format nil "~A must be ~A, got ~A" kw (cdr entry)
                              (or (json-type-of value) (type-of value)))))))

(defun build-schema-fn (session node info cnode)
  (let* ((dialect (info-dialect info))
         (legacy-ref (and (< (dialect-order dialect) 2019)
                          (nth-value 1 (gethash "$ref" node))))
         (entries '())
         (unevaluated nil))
    (flet ((add (kw value)
             (let ((compiler (gethash kw *keyword-compilers*)))
               (when (and compiler
                          (keyword-in-dialect-p dialect kw)
                          (keyword-active-p info kw))
                 (let* ((abs (concatenate 'string (info-location info) "/"
                                          (escape-pointer-token kw)))
                        (kfn (progn (%check-keyword-value kw value abs)
                               (funcall compiler value node info session abs))))
                   (when kfn
                     (when (member kw '("unevaluatedItems" "unevaluatedProperties")
                                   :test #'string=)
                       (setf unevaluated t))
                     (push (list (%keyword-rank kw) kw kfn) entries)))))))
      (if legacy-ref
          (add "$ref" (gethash "$ref" node))
          (maphash #'add node)))
    (let* ((sorted (stable-sort (nreverse entries) #'< :key #'first))
           (kws (coerce (mapcar #'second sorted) 'simple-vector))
           (kfns (coerce (mapcar #'third sorted) 'simple-vector))
           (n (length kfns))
           (resource (cnode-resource cnode)))
      (lambda (instance ctx ann)
        (let ((depth (incf (ctx-depth ctx))))
          (when (> depth (ctx-max-depth ctx))
            (error 'json-schema-limit-error :limit :max-depth :value (ctx-max-depth ctx)
                                            :message "schema evaluation nested too deep"))
          (let ((pushed (unless (eq resource (car (ctx-scope ctx)))
                          (push resource (ctx-scope ctx))
                          t))
                (local (if (and unevaluated (or ann (or (json-object-p instance)
                                                        (json-array-p instance))))
                           (make-ann)
                           ann))
                (valid t)
                (verbose (ctx-verbose ctx)))
            (dotimes (i n)
              (unless (if verbose
                          (progn (push (svref kws i) (ctx-kpath ctx))
                                 (prog1 (funcall (the function (svref kfns i)) instance ctx local)
                                   (pop (ctx-kpath ctx))))
                          (funcall (the function (svref kfns i)) instance ctx local))
                (setf valid nil)
                (unless verbose (return))))
            (when pushed (pop (ctx-scope ctx)))
            (decf (ctx-depth ctx))
            (when (and valid unevaluated ann (not (eq ann local)))
              (merge-ann ann local))
            valid))))))

;;; Reference resolution ------------------------------------------------------------

(defun %resolve-target (session info ref)
  "REF string relative to INFO's base → (values node info uri). Signals on failure."
  (let ((uri (uri-resolve (resource-uri (info-resource info)) ref)))
    (loop
      (restart-case
          (multiple-value-bind (node ninfo found)
              (lookup-uri (session-registry session) uri
                          :resolver (session-resolver session))
            (cond
              ((and found ninfo) (return (values node ninfo uri)))
              (found
               (return (values node (make-node-info :resource (info-resource info)
                                                    :pointer ""
                                                    :dialect (info-dialect info)
                                                    :vocabs (info-vocabs info))
                               uri)))
              (t (error 'json-schema-ref-error :ref uri
                                               :message (format nil "from ~A"
                                                                (info-location info))))))
        (use-value (schema)
          :report "Use a schema in place of the unresolved reference"
          (let ((node (normalize-json schema)))
            (return (values node (make-node-info :resource (info-resource info)
                                                 :pointer ""
                                                 :dialect (info-dialect info)
                                                 :vocabs (info-vocabs info))
                            uri))))
        (register-schema (document)
          :report "Register a document at the URI and retry"
          (index-document (session-registry session) (normalize-json document)
                          (uri-base uri) :dialect (info-dialect info)))))))

(defun %ref-kfn (target abs label)
  (lambda (instance ctx ann)
    (when (loop for (c . inst) in (ctx-refs ctx)
                thereis (and (eq c target) (eq inst instance)))
      (error 'json-schema-ref-cycle :ref (cnode-location target)))
    (push (cons target instance) (ctx-refs ctx))
    (let ((ok (collecting (ctx children) (sub target instance ctx ann)
                (%unit-for ctx abs (format nil "~A target failed" label) children))))
      (pop (ctx-refs ctx))
      ok)))

(defkeyword "$ref" (value node info session abs)
  (unless (stringp value)
    (error 'json-schema-invalid-schema :schema-location abs :message "$ref must be a string"))
  (multiple-value-bind (tnode tinfo) (%resolve-target session info value)
    (%ref-kfn (compile-node session tnode tinfo) abs "$ref")))

(defun %dynamic-target (ctx name fallback)
  (let ((session (ctx-session ctx)))
    (dolist (res (reverse (ctx-scope ctx)) fallback)
      (let ((node (gethash name (resource-dynamic-anchors res))))
        (when node
          (return (compile-node session node
                                (registry-info (session-registry session) node))))))))

(defkeyword "$dynamicRef" (value node info session abs)
  (unless (stringp value)
    (error 'json-schema-invalid-schema :schema-location abs :message "$dynamicRef must be a string"))
  (multiple-value-bind (tnode tinfo uri) (%resolve-target session info value)
    (let* ((target (compile-node session tnode tinfo))
           (frag (nth-value 1 (uri-split uri)))
           (name (and frag (plusp (length frag)) (not (pointer-fragment-p frag))
                      (fragment-decode frag)))
           (dynamic (and name (json-object-p tnode)
                         (eq tnode (gethash name (resource-dynamic-anchors
                                                  (info-resource tinfo)))))))
      (if (not dynamic)
          (%ref-kfn target abs "$dynamicRef")
          (lambda (instance ctx ann)
            (funcall (%ref-kfn (%dynamic-target ctx name target) abs "$dynamicRef")
                     instance ctx ann))))))

(defkeyword "$recursiveRef" (value node info session abs)
  (multiple-value-bind (tnode tinfo) (%resolve-target session info value)
    (let ((target (compile-node session tnode tinfo)))
      (if (not (resource-recursive-anchor-p (info-resource tinfo)))
          (%ref-kfn target abs "$recursiveRef")
          (lambda (instance ctx ann)
            (let ((chosen (info-resource tinfo)))
              (dolist (res (ctx-scope ctx))
                (if (resource-recursive-anchor-p res)
                    (setf chosen res)
                    (return)))
              (let ((cn (if (eq chosen (info-resource tinfo))
                            target
                            (compile-node (ctx-session ctx) (resource-node chosen)
                                          (registry-info (session-registry (ctx-session ctx))
                                                         (resource-node chosen))))))
                (funcall (%ref-kfn cn abs "$recursiveRef") instance ctx ann))))))))

;;; Type, enum, const ---------------------------------------------------------------

(defun %type-predicate (name dialect)
  (cond
    ((string= name "integer")
     (if (= (dialect-order dialect) 4) #'integerp #'json-integer-p))
    ((string= name "number") #'json-number-p)
    ((string= name "string") #'stringp)
    ((string= name "boolean") #'json-bool-p)
    ((string= name "null") #'json-null-p)
    ((string= name "object") #'json-object-p)
    ((string= name "array") #'json-array-p)
    (t (constantly nil))))

(defkeyword "type" (value node info session abs dialect)
  (let* ((names (if (json-array-p value) (coerce value 'list) (list value)))
         (preds (mapcar (lambda (n) (%type-predicate n dialect))
                        (remove-if-not #'stringp names))))
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (or (loop for p in preds thereis (funcall (the function p) instance))
          (fail ctx abs "expected ~{~A~^ or ~}, got ~A" names (json-type-of instance))))))

(defkeyword "enum" (value node info session abs)
  (let ((items (if (json-array-p value) value (vector value))))
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (or (position instance items :test #'json-equal)
          (fail ctx abs "value is not one of the enum members")))))

(defkeyword "const" (value node info session abs)
  (lambda (instance ctx ann)
    (declare (ignore ann))
    (or (json-equal instance value)
        (fail ctx abs "value does not equal the const"))))

;;; Numbers -------------------------------------------------------------------------

(defun %exact (x)
  (if (floatp x) (rationalize x) x))

(defun multiple-of-p (value factor)
  (let ((q (/ (%exact value) (%exact factor))))
    (integerp q)))

(defkeyword "multipleOf" (value node info session abs)
  (when (and (json-number-p value) (plusp value))
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (or (not (json-number-p instance))
          (multiple-of-p instance value)
          (fail ctx abs "~A is not a multiple of ~A" instance value)))))

(defun %bound-kfn (value abs exclusive-p cmp label)
  (lambda (instance ctx ann)
    (declare (ignore ann))
    (or (not (json-number-p instance))
        (funcall cmp instance value)
        (fail ctx abs "~A must be ~:[~;strictly ~]~A ~A" instance exclusive-p label value))))

(defkeyword "maximum" (value node info session abs dialect)
  (when (json-number-p value)
    (let ((excl (and (= (dialect-order dialect) 4)
                     (eq (gethash "exclusiveMaximum" node) t))))
      (%bound-kfn value abs excl (if excl #'< #'<=) "at most"))))

(defkeyword "minimum" (value node info session abs dialect)
  (when (json-number-p value)
    (let ((excl (and (= (dialect-order dialect) 4)
                     (eq (gethash "exclusiveMinimum" node) t))))
      (%bound-kfn value abs excl (if excl #'> #'>=) "at least"))))

(defkeyword "exclusiveMaximum" (value node info session abs)
  (when (json-number-p value)
    (%bound-kfn value abs t #'< "below")))

(defkeyword "exclusiveMinimum" (value node info session abs)
  (when (json-number-p value)
    (%bound-kfn value abs t #'> "above")))

;;; Strings ----------------------------------------------------------------------------

(defkeyword "maxLength" (value node info session abs)
  (when (json-number-p value)
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (or (not (stringp instance))
          (<= (length instance) value)
          (fail ctx abs "string longer than ~A" value)))))

(defkeyword "minLength" (value node info session abs)
  (when (json-number-p value)
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (or (not (stringp instance))
          (>= (length instance) value)
          (fail ctx abs "string shorter than ~A" value)))))

(defun session-scanner (session pattern)
  (or (gethash pattern (session-scanners session))
      (setf (gethash pattern (session-scanners session))
            (compile-ecma-regex pattern))))

(defkeyword "pattern" (value node info session abs)
  (when (stringp value)
    (let ((scanner (session-scanner session value)))
      (lambda (instance ctx ann)
        (declare (ignore ann))
        (or (not (stringp instance))
            (regex-match-p scanner instance)
            (fail ctx abs "string does not match pattern ~S" value))))))

(defkeyword "format" (value node info session abs dialect)
  (when (stringp value)
    (let ((assert (or (session-format-assertion session)
                      (member "format-assertion" (info-vocabs info) :test #'string=)))
          (checker (find-format-checker value)))
      (when (and assert checker)
        (lambda (instance ctx ann)
          (declare (ignore ann))
          (or (funcall checker instance)
              (fail ctx abs "value is not a valid ~A" value)))))))

;;; Arrays ---------------------------------------------------------------------------------

(defkeyword "maxItems" (value node info session abs)
  (when (json-number-p value)
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (or (not (json-array-p instance))
          (<= (length instance) value)
          (fail ctx abs "more than ~A items" value)))))

(defkeyword "minItems" (value node info session abs)
  (when (json-number-p value)
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (or (not (json-array-p instance))
          (>= (length instance) value)
          (fail ctx abs "fewer than ~A items" value)))))

(defun unique-items-p (seq)
  (let ((n (length seq)))
    (if (< n 16)
        (loop for i from 0 below n
              always (loop for j from (1+ i) below n
                           never (json-equal (aref seq i) (aref seq j))))
        (let ((buckets (make-hash-table)))
          (loop for x across seq
                for h = (json-hash x)
                always (let ((bucket (gethash h buckets)))
                         (unless (member x bucket :test #'json-equal)
                           (push x (gethash h buckets))
                           t)))))))

(defkeyword "uniqueItems" (value node info session abs)
  (when (eq value t)
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (or (not (json-array-p instance))
          (unique-items-p instance)
          (fail ctx abs "array items are not unique")))))

(defun %items-tuple-kfn (session info subs keyword abs additional additional-abs)
  "Tuple validation for prefixItems / array-form items (+ additionalItems)."
  (let* ((cnodes (loop for s across subs for i from 0
                       collect (compile-child session info s keyword i)))
         (cvec (coerce cnodes 'simple-vector))
         (n (length cvec))
         (add (and additional
                   (compile-child session info (car additional) "additionalItems"))))
    (lambda (instance ctx ann)
      (if (not (json-array-p instance))
          t
          (let* ((len (length instance))
                 (ok
                   (collecting (ctx children)
                       (let ((ok t))
                         (dotimes (i (min n len))
                           (unless (with-ki (ctx i i) (sub (svref cvec i) (aref instance i) ctx nil))
                             (setf ok nil)
                             (unless (ctx-verbose ctx) (return))))
                         ok)
                     (%unit-for ctx abs "items do not match the tuple" children))))
            (when ann
              (setf (ann-items ann) (max (ann-items ann) (min n len))))
            (if (and add (> len n))
                (let ((add-ok
                        (if (ctx-verbose ctx)
                            (progn
                              (pop (ctx-kpath ctx))
                              (push "additionalItems" (ctx-kpath ctx))
                              (prog1
                                  (collecting (ctx children)
                                      (let ((ok t))
                                        (loop for i from n below len
                                              do (unless (with-i (ctx i) (sub add (aref instance i) ctx nil))
                                                   (setf ok nil)))
                                        ok)
                                    (%unit-for ctx additional-abs "additional items do not match" children))
                                (pop (ctx-kpath ctx))
                                (push keyword (ctx-kpath ctx))))
                            (loop for i from n below len
                                  always (sub add (aref instance i) ctx nil)))))
                  (when (and ann add-ok) (setf (ann-all-items ann) t))
                  (and ok add-ok))
                ok))))))

(defun %items-all-kfn (cnode abs start)
  (lambda (instance ctx ann)
    (if (or (not (json-array-p instance)) (<= (length instance) start))
        t
        (let ((ok (collecting (ctx children)
                      (let ((ok t))
                        (loop for i from start below (length instance)
                              do (unless (with-i (ctx i) (sub cnode (aref instance i) ctx nil))
                                   (setf ok nil)
                                   (unless (ctx-verbose ctx) (return))))
                        ok)
                    (%unit-for ctx abs "items do not match" children))))
          (when (and ann ok) (setf (ann-all-items ann) t))
          ok))))

(defkeyword "prefixItems" (value node info session abs)
  (when (json-array-p value)
    (%items-tuple-kfn session info value "prefixItems" abs nil nil)))

(defkeyword "items" (value node info session abs dialect)
  (cond
    ((>= (dialect-order dialect) 2020)
     (let ((prefix (gethash "prefixItems" node)))
       (%items-all-kfn (compile-child session info value "items") abs
                       (if (json-array-p prefix) (length prefix) 0))))
    ((json-array-p value)
     (multiple-value-bind (add present) (gethash "additionalItems" node)
       (%items-tuple-kfn session info value "items" abs
                         (and present (list add))
                         (concatenate 'string (info-location info) "/additionalItems"))))
    (t (%items-all-kfn (compile-child session info value "items") abs 0))))

(defkeyword "contains" (value node info session abs dialect)
  (let* ((cn (compile-child session info value "contains"))
         (o (dialect-order dialect))
         (minc (if (>= o 2019) (gethash "minContains" node 1) 1))
         (maxc (and (>= o 2019) (gethash "maxContains" node)))
         (minc (if (json-number-p minc) minc 1))
         (maxc (and (json-number-p maxc) maxc))
         (annotate (>= o 2020)))
    (lambda (instance ctx ann)
      (if (not (json-array-p instance))
          t
          (let ((count 0) (matched '()))
            (dotimes (i (length instance))
              (when (let ((saved (ctx-errors ctx)))
                      (prog1 (with-i (ctx i) (sub cn (aref instance i) ctx nil))
                        (setf (ctx-errors ctx) saved)))
                (incf count)
                (when (and annotate ann) (push i matched))))
            (cond
              ((< count minc)
               (fail ctx abs "array contains ~D matching items, needs at least ~A" count minc))
              ((and maxc (> count maxc))
               (fail ctx abs "array contains ~D matching items, allows at most ~A" count maxc))
              (t
               (when ann
                 (setf (ann-item-set ann) (union matched (ann-item-set ann))))
               t)))))))

(defkeyword "unevaluatedItems" (value node info session abs)
  (let ((cn (compile-child session info value "unevaluatedItems")))
    (lambda (instance ctx ann)
      (if (or (not (json-array-p instance)) (null ann) (ann-all-items ann))
          (progn (when (and ann (json-array-p instance)) (setf (ann-all-items ann) t)) t)
          (let ((ok (collecting (ctx children)
                        (let ((ok t))
                          (dotimes (i (length instance))
                            (unless (ann-item-p ann i)
                              (unless (with-i (ctx i) (sub cn (aref instance i) ctx nil))
                                (setf ok nil)
                                (unless (ctx-verbose ctx) (return)))))
                          ok)
                      (%unit-for ctx abs "unevaluated items do not match" children))))
            (when ok (setf (ann-all-items ann) t))
            ok)))))

;;; Objects --------------------------------------------------------------------------------

(defkeyword "maxProperties" (value node info session abs)
  (when (json-number-p value)
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (or (not (json-object-p instance))
          (<= (hash-table-count instance) value)
          (fail ctx abs "more than ~A properties" value)))))

(defkeyword "minProperties" (value node info session abs)
  (when (json-number-p value)
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (or (not (json-object-p instance))
          (>= (hash-table-count instance) value)
          (fail ctx abs "fewer than ~A properties" value)))))

(defkeyword "required" (value node info session abs)
  (when (and (json-array-p value) (plusp (length value)))
    (let ((names (coerce value 'list)))
      (lambda (instance ctx ann)
        (declare (ignore ann))
        (if (not (json-object-p instance))
            t
            (let ((missing (loop for k in names
                                 unless (nth-value 1 (gethash k instance))
                                   collect k)))
              (or (null missing)
                  (fail ctx abs "missing required ~{~S~^, ~}" missing))))))))

(defun %required-kfn (map abs label)
  "MAP: list of (property . required-names)."
  (lambda (instance ctx ann)
    (declare (ignore ann))
    (if (not (json-object-p instance))
        t
        (let ((ok t))
          (loop for (prop . names) in map
                when (nth-value 1 (gethash prop instance))
                  do (let ((missing (loop for k in names
                                          unless (nth-value 1 (gethash k instance))
                                            collect k)))
                       (when missing
                         (setf ok nil)
                         (fail ctx abs "~A ~S needs ~{~S~^, ~}" label prop missing)
                         (unless (ctx-verbose ctx) (return)))))
          ok))))

(defun %schema-deps-kfn (map abs)
  "MAP: list of (property . cnode). Applies to the same instance."
  (lambda (instance ctx ann)
    (if (not (json-object-p instance))
        t
        (collecting (ctx children)
            (let ((ok t))
              (loop for (prop . cn) in map
                    when (nth-value 1 (gethash prop instance))
                      do (unless (with-k (ctx prop) (sub cn instance ctx ann))
                           (setf ok nil)
                           (unless (ctx-verbose ctx) (return))))
              ok)
          (%unit-for ctx abs "dependent schema failed" children)))))

(defkeyword "dependentRequired" (value node info session abs)
  (when (json-object-p value)
    (let ((map '()))
      (maphash (lambda (k v) (when (json-array-p v) (push (cons k (coerce v 'list)) map))) value)
      (%required-kfn map abs "property"))))

(defkeyword "dependentSchemas" (value node info session abs)
  (when (json-object-p value)
    (let ((map '()))
      (maphash (lambda (k v)
                 (push (cons k (compile-child session info v "dependentSchemas" k)) map))
               value)
      (%schema-deps-kfn map abs))))

(defkeyword "dependencies" (value node info session abs)
  (when (json-object-p value)
    (let ((req '()) (schemas '()))
      (maphash (lambda (k v)
                 (if (json-array-p v)
                     (push (cons k (coerce v 'list)) req)
                     (push (cons k (compile-child session info v "dependencies" k)) schemas)))
               value)
      (let ((r (and req (%required-kfn req abs "dependency")))
            (s (and schemas (%schema-deps-kfn schemas abs))))
        (cond
          ((and r s) (lambda (instance ctx ann)
                       (let ((a (funcall r instance ctx ann)))
                         (if (or a (ctx-verbose ctx))
                             (and (funcall s instance ctx ann) a)
                             nil))))
          (t (or r s)))))))

(defun %compile-patterns (session info value)
  (when (json-object-p value)
    (let ((out '()))
      (maphash (lambda (pat sub)
                 (push (list pat (session-scanner session pat)
                             (compile-child session info sub "patternProperties" pat))
                       out))
               value)
      (nreverse out))))

(defkeyword "properties" (value node info session abs)
  (when (json-object-p value)
    (let ((props '()))
      (maphash (lambda (k v) (push (cons k (compile-child session info v "properties" k)) props))
               value)
      (lambda (instance ctx ann)
        (if (not (json-object-p instance))
            t
            (collecting (ctx children)
                (let ((ok t))
                  (loop for (k . cn) in props
                        do (multiple-value-bind (v present) (gethash k instance)
                             (when present
                               (when ann (ann-mark-prop ann k))
                               (unless (with-ki (ctx k k) (sub cn v ctx nil))
                                 (setf ok nil)
                                 (unless (ctx-verbose ctx) (return))))))
                  ok)
              (%unit-for ctx abs "properties do not match" children)))))))

(defkeyword "patternProperties" (value node info session abs)
  (let ((pats (%compile-patterns session info value)))
    (when pats
      (lambda (instance ctx ann)
        (if (not (json-object-p instance))
            t
            (collecting (ctx children)
                (let ((ok t))
                  (block scan
                    (maphash (lambda (k v)
                               (loop for (pat scanner cn) in pats
                                     when (regex-match-p scanner k)
                                       do (when ann (ann-mark-prop ann k))
                                          (unless (with-ki (ctx pat k) (sub cn v ctx nil))
                                            (setf ok nil)
                                            (unless (ctx-verbose ctx) (return-from scan)))))
                             instance))
                  ok)
              (%unit-for ctx abs "pattern properties do not match" children)))))))

(defkeyword "additionalProperties" (value node info session abs)
  (let* ((cn (compile-child session info value "additionalProperties"))
         (props (let ((p (gethash "properties" node)))
                  (when (json-object-p p)
                    (loop for k being the hash-keys of p collect k))))
         (props (and props (let ((h (make-hash-table :test #'equal)))
                             (dolist (k props h) (setf (gethash k h) t)))))
         (scanners (let ((p (gethash "patternProperties" node)))
                     (when (json-object-p p)
                       (loop for pat being the hash-keys of p
                             collect (session-scanner session pat))))))
    (lambda (instance ctx ann)
      (if (not (json-object-p instance))
          t
          (let ((ok (collecting (ctx children)
                        (let ((ok t))
                          (block scan
                            (maphash (lambda (k v)
                                       (unless (or (and props (gethash k props))
                                                   (loop for s in scanners
                                                         thereis (regex-match-p s k)))
                                         (unless (with-i (ctx k) (sub cn v ctx nil))
                                           (setf ok nil)
                                           (unless (ctx-verbose ctx) (return-from scan)))))
                                     instance))
                          ok)
                      (%unit-for ctx abs "additional properties are not allowed" children))))
            (when (and ok ann) (setf (ann-all-props ann) t))
            ok)))))

(defkeyword "propertyNames" (value node info session abs)
  (let ((cn (compile-child session info value "propertyNames")))
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (if (not (json-object-p instance))
          t
          (collecting (ctx children)
              (let ((ok t))
                (block scan
                  (maphash (lambda (k v)
                             (declare (ignore v))
                             (unless (with-i (ctx k) (sub cn k ctx nil))
                               (setf ok nil)
                               (unless (ctx-verbose ctx) (return-from scan))))
                           instance))
                ok)
            (%unit-for ctx abs "property names do not match" children))))))

(defkeyword "unevaluatedProperties" (value node info session abs)
  (let ((cn (compile-child session info value "unevaluatedProperties")))
    (lambda (instance ctx ann)
      (if (or (not (json-object-p instance)) (null ann) (ann-all-props ann))
          (progn (when (and ann (json-object-p instance)) (setf (ann-all-props ann) t)) t)
          (let ((ok (collecting (ctx children)
                        (let ((ok t))
                          (block scan
                            (maphash (lambda (k v)
                                       (unless (ann-prop-p ann k)
                                         (unless (with-i (ctx k) (sub cn v ctx nil))
                                           (setf ok nil)
                                           (unless (ctx-verbose ctx) (return-from scan)))))
                                     instance))
                          ok)
                      (%unit-for ctx abs "unevaluated properties are not allowed" children))))
            (when ok (setf (ann-all-props ann) t))
            ok)))))

;;; Applicators -----------------------------------------------------------------------------

(defun %compile-array (session info value keyword)
  (when (json-array-p value)
    (loop for s across value for i from 0
          collect (compile-child session info s keyword i))))

(defkeyword "allOf" (value node info session abs)
  (let ((subs (%compile-array session info value "allOf")))
    (lambda (instance ctx ann)
      (collecting (ctx children)
          (let ((ok t))
            (loop for cn in subs for i from 0
                  do (unless (with-k (ctx i) (sub cn instance ctx ann))
                       (setf ok nil)
                       (unless (ctx-verbose ctx) (return))))
            ok)
        (%unit-for ctx abs "not all subschemas match" children)))))

(defun %try (cn instance ctx ann)
  "Evaluate CN with a fresh annotation set; merge it into ANN on success."
  (if ann
      (let* ((local (make-ann))
             (ok (sub cn instance ctx local)))
        (when ok (merge-ann ann local))
        ok)
      (sub cn instance ctx nil)))

(defkeyword "anyOf" (value node info session abs)
  (let ((subs (%compile-array session info value "anyOf")))
    (lambda (instance ctx ann)
      (collecting (ctx children)
          (let ((ok nil))
            (loop for cn in subs for i from 0
                  do (when (with-k (ctx i) (%try cn instance ctx ann))
                       (setf ok t)
                       (unless (or ann (ctx-verbose ctx)) (return))))
            ok)
        (%unit-for ctx abs "no subschema matches" children)))))

(defkeyword "oneOf" (value node info session abs)
  (let ((subs (%compile-array session info value "oneOf")))
    (lambda (instance ctx ann)
      (let ((count 0) (matches '()))
        (let ((ok (collecting (ctx children)
                      (progn
                        (loop for cn in subs for i from 0
                              do (let ((local (and ann (make-ann))))
                                   (when (with-k (ctx i) (sub cn instance ctx local))
                                     (incf count)
                                     (push i matches)
                                     (when local (merge-ann ann local))
                                     (when (> count 1) (return)))))
                        (= count 1))
                    (%unit-for ctx abs
                               (if (zerop count)
                                   "no subschema matches"
                                   (format nil "more than one subschema matches (~{~A~^, ~})"
                                           (reverse matches)))
                               (and (zerop count) children)))))
          ok)))))

(defkeyword "not" (value node info session abs)
  (let ((cn (compile-child session info value "not")))
    (lambda (instance ctx ann)
      (declare (ignore ann))
      (let ((saved (ctx-errors ctx)))
        (let ((inner (sub cn instance ctx nil)))
          (setf (ctx-errors ctx) saved)
          (if inner
              (fail ctx abs "value matches a schema it must not")
              t))))))

(defkeyword "if" (value node info session abs)
  (let ((if-cn (compile-child session info value "if"))
        (then-cn (multiple-value-bind (v p) (gethash "then" node)
                   (and p (compile-child session info v "then"))))
        (else-cn (multiple-value-bind (v p) (gethash "else" node)
                   (and p (compile-child session info v "else"))))
        (loc (info-location info)))
    (progn
      (lambda (instance ctx ann)
        (let* ((saved (ctx-errors ctx))
               (cond-ok (prog1 (%try if-cn instance ctx ann)
                          (setf (ctx-errors ctx) saved)))
               (branch (if cond-ok then-cn else-cn))
               (kw (if cond-ok "then" "else")))
          (if (null branch)
              t
              (progn
                (when (ctx-verbose ctx)
                  (pop (ctx-kpath ctx))
                  (push kw (ctx-kpath ctx)))
                (prog1
                    (collecting (ctx children) (sub branch instance ctx ann)
                      (%unit-for ctx (concatenate 'string loc "/" kw)
                                 (format nil "~A branch failed" kw) children))
                  (when (ctx-verbose ctx)
                    (pop (ctx-kpath ctx))
                    (push "if" (ctx-kpath ctx)))))))))))

;;; Compile / evaluate entry points ---------------------------------------------------------

(defun %compile-dynamic-anchors (session)
  "Compile every $dynamicAnchor / $recursiveAnchor target of the resources
   reached so far, so runtime lookups never compile."
  (loop
    (let ((before (hash-table-count (session-compiled session))))
      (loop for res in (loop for r being the hash-keys of (session-resources session)
                             collect r)
            do (maphash (lambda (name node)
                          (declare (ignore name))
                          (compile-node session node
                                        (registry-info (session-registry session) node)))
                        (resource-dynamic-anchors res))
               (when (resource-recursive-anchor-p res)
                 (compile-node session (resource-node res)
                               (registry-info (session-registry session)
                                              (resource-node res)))))
      (when (= before (hash-table-count (session-compiled session)))
        (return)))))

(defun compile-validator (source &key draft (registry *schema-registry*)
                                   (resolver *schema-resolver*) (base-uri "")
                                   format-assertion (max-depth *max-evaluation-depth*))
  "SOURCE (JSON tree, plist, document, validator) → JSON-SCHEMA-VALIDATOR.
   DRAFT is the dialect for a schema without $schema (default *DEFAULT-DRAFT*).
   REGISTRY holds other documents for $ref; RESOLVER fetches unknown URIs
   (default offline). FORMAT-ASSERTION T makes \"format\" an assertion."
  (when (json-schema-validator-p source)
    (return-from compile-validator source))
  (let* ((doc (if (json-schema-document-p source) source (parse-document source)))
         (node (json-schema-table doc))
         (dialect (find-dialect (or draft
                                    (and (json-schema-document-p source)
                                         (json-schema-draft source))
                                    *default-draft*)))
         (local (make-schema-registry :parent registry))
         (*indexing-resolver* resolver)
         (resource (index-document local node base-uri :dialect dialect))
         (session (%make-session :registry local :resolver resolver
                                 :format-assertion format-assertion))
         (info (or (registry-info local node)
                   (make-node-info :resource resource :pointer ""
                                   :dialect (resource-dialect resource)
                                   :vocabs (resource-vocabs resource))))
         (root (compile-node session node info)))
    (%compile-dynamic-anchors session)
    (%make-validator :root root :document node
                     :draft (dialect-name (info-dialect info))
                     :session session :max-depth max-depth)))

(defun %run (validator instance verbose)
  (let ((ctx (%make-ctx :verbose verbose
                        :max-depth (validator-max-depth validator)
                        :session (validator-session validator))))
    (values (sub (validator-root validator) (normalize-json instance) ctx nil)
            (nreverse (ctx-errors ctx)))))

(defun %unit-json (unit &key (children t))
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "valid" ht) nil
          (gethash "keywordLocation" ht) (unit-keyword-location unit)
          (gethash "absoluteKeywordLocation" ht) (unit-absolute-keyword-location unit)
          (gethash "instanceLocation" ht) (unit-instance-location unit))
    (when (unit-error unit)
      (setf (gethash "error" ht) (unit-error unit)))
    (when (and children (unit-children unit))
      (setf (gethash "errors" ht)
            (map 'vector (lambda (u) (%unit-json (%condense u))) (unit-children unit))))
    ht))

(defun %condense (unit)
  "Detailed output: a unit with one child and no message of its own collapses."
  (let ((kids (unit-children unit)))
    (if (and kids (null (rest kids)))
        (%condense (first kids))
        unit)))

(defun %flatten (units)
  (loop for u in units
        append (cons u (%flatten (unit-children u)))))

(defun evaluate-instance (schema instance &key (output :flag))
  "Validate INSTANCE. Returns (values valid-p output) where OUTPUT is a JSON
   hash-table in the JSON Schema output format :flag, :basic or :detailed."
  (let ((validator (compile-validator schema)))
    (multiple-value-bind (valid units) (%run validator instance (not (eq output :flag)))
      (let ((ht (make-hash-table :test #'equal)))
        (setf (gethash "valid" ht) (and valid t))
        (unless valid
          (ecase output
            (:flag)
            (:basic
             (setf (gethash "errors" ht)
                   (map 'vector (lambda (u) (%unit-json u :children nil)) (%flatten units))))
            (:detailed
             (setf (gethash "keywordLocation" ht) ""
                   (gethash "instanceLocation" ht) ""
                   (gethash "errors" ht)
                   (map 'vector (lambda (u) (%unit-json (%condense u))) units)))))
        (values (and valid t) ht)))))

(defun %leaf-issues (units)
  (loop for u in (%flatten units)
        unless (unit-children u)
          collect (make-schema-issue
                   :path (mapcar (lambda (tok)
                                   (if (every #'digit-char-p tok)
                                       (parse-integer tok)
                                       tok))
                                 (parse-pointer (unit-instance-location u)))
                   :message (format nil "~A: ~A" (unit-keyword-location u) (unit-error u)))))

(defun validate-instance (schema instance)
  "Validate INSTANCE against a JSON Schema document / validator.
   Signals JSON-SCHEMA-VALIDATION-ERROR (issues + basic output). Returns INSTANCE."
  (let ((validator (compile-validator schema)))
    (unless (%run validator instance nil)
      (multiple-value-bind (valid units) (%run validator instance t)
        (declare (ignore valid))
        (error 'json-schema-validation-error
               :issues (%leaf-issues units)
               :output (nth-value 1 (evaluate-instance validator instance :output :basic)))))
    instance))

(defun valid-instance-p (schema instance)
  "T when INSTANCE is valid (flag output). Schema errors still signal."
  (values (%run (compile-validator schema) instance nil)))
