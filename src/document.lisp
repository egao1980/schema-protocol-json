(in-package #:schema-protocol-json)

(defvar *class-validators* (make-hash-table :test #'eq)
  "schema-class → validator for keywords the class cannot express.")

(defvar *pattern-sources* (make-hash-table :test #'eq)
  "Pattern predicate → its ECMA-262 source, so emit can write it back.")

(defvar *class-sources* (make-hash-table :test #'eq)
  "Compiled schema-class → the JSON Schema node it came from, so emit can
   write back the keywords the class cannot express (#19).")


(defun detect-draft (table)
  "$schema of TABLE → dialect name, or NIL (absent / not a standard URI)."
  (let* ((uri (and (hash-table-p table) (gethash "$schema" table)))
         (dialect (dialect-for-uri uri)))
    (and dialect (dialect-name dialect))))

(defun stringify-key (key)
  (etypecase key
    (string key)
    (symbol (string-downcase (symbol-name key)))
    (character (string key))))

(defun wire-json (value)
  "Lisp value as it goes on the wire: keywords (other than :NULL) become
   lower-case strings, recursively; everything else as STRINGIFY-JSON."
  (cond
    ((eq value :null) value)
    ((keywordp value) (string-downcase (symbol-name value)))
    ((hash-table-p value)
     (let ((out (make-hash-table :test #'equal)))
       (maphash (lambda (k v) (setf (gethash (stringify-key k) out) (wire-json v))) value)
       out))
    ((and (vectorp value) (not (stringp value))) (map 'vector #'wire-json value))
    ((and (consp value) (not (keywordp (first value))) (not (consp (first value))))
     (map 'vector #'wire-json value))
    (t (let ((s (stringify-json value)))
         (if (eq s value) value (wire-json s))))))

(defun stringify-json (value)
  (cond
    ((hash-table-p value)
     (let ((out (make-hash-table :test #'equal)))
       (maphash (lambda (k v)
                  (setf (gethash (stringify-key k) out) (stringify-json v)))
                value)
       out))
    ((and (vectorp value) (not (stringp value)))
     (map 'vector #'stringify-json value))
    ((and (listp value) (keywordp (first value)))
     (let ((out (make-hash-table :test #'equal)))
       (loop for (k v) on value by #'cddr
             do (setf (gethash (stringify-key k) out) (stringify-json v)))
       out))
    ((and (listp value) (consp (first value)))
     (let ((out (make-hash-table :test #'equal)))
       (dolist (pair value out)
         (setf (gethash (stringify-key (car pair)) out) (stringify-json (cdr pair))))))
    ((listp value)
     ;; a plain list is a JSON array (#27); NIL stays false
     (if value (map 'vector #'stringify-json value) value))
    (t value)))

(defun %maybe-decode (source format)
  (if (null format)
      source
      (let* ((pkg (find-package "SERDES-PROTOCOL"))
             (fn (and pkg (find-symbol "DECODE" pkg))))
        (unless fn
          (error 'json-schema-error :message "load serdes-protocol to use :format"))
        (funcall fn source :format format))))

(defun %decode-text (text)
  (handler-case (json-protocol:decode text)
    (json-protocol:json-error (e)
      (error 'json-schema-error
             :message (format nil "a string is read as JSON text, and this is none: ~A" e)))))

(defun table-from-source (source &key format)
  "SOURCE → schema: a table with string keys, or a boolean. A string is JSON text
(with FORMAT, text in that format). What is no schema signals JSON-SCHEMA-ERROR."
  (let* ((source (cond (format (%maybe-decode source format))
                       ((stringp source) (%decode-text source))
                       (t source)))
         (table (cond
                  ((typep source 'json-schema-document) (json-schema-table source))
                  ((or (hash-table-p source) (listp source)) (stringify-json source))
                  (t source))))
    ;; JSON Schema boolean: true accepts all, false rejects all.
    (unless (or (hash-table-p table) (member table '(t nil)))
      (error 'json-schema-error
             :message (format nil "cannot read JSON Schema from ~S" (type-of source))))
    table))

(defclass json-schema-document ()
  ((table :initarg :table :reader json-schema-table)
   (draft :initarg :draft :reader json-schema-draft :initform nil))
  (:documentation "Parsed JSON Schema document (hash-table, string keys)."))

(defun json-schema-document-p (object)
  (typep object 'json-schema-document))

(defun parse-document (source &key draft format)
  "SOURCE (hash-table / plist / alist / string+format) → JSON-SCHEMA-DOCUMENT."
  (let ((table (table-from-source source :format format)))
    (make-instance 'json-schema-document
                   :table table
                   :draft (if draft (canonical-draft draft) (detect-draft table)))))
