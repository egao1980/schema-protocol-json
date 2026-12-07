(in-package #:schema-protocol-json)

;;; JSON values as json-protocol decodes them: objects are EQUAL hash-tables
;;; with string keys, arrays are vectors, null is :NULL, false/true are NIL/T.

(declaim (inline json-null-p json-object-p json-array-p json-number-p json-bool-p))

(defun json-null-p (value) (eq value :null))
(defun json-bool-p (value) (or (eq value t) (eq value nil)))
(defun json-object-p (value) (hash-table-p value))
(defun json-array-p (value) (and (vectorp value) (not (stringp value))))
(defun json-number-p (value) (realp value))

(defun json-integer-p (value)
  (or (integerp value)
      (and (floatp value) (= value (ffloor value)))))

(defun json-type-of (value)
  (cond
    ((json-null-p value) "null")
    ((json-bool-p value) "boolean")
    ((stringp value) "string")
    ((json-integer-p value) "integer")
    ((json-number-p value) "number")
    ((json-object-p value) "object")
    ((json-array-p value) "array")
    (t nil)))

(defun json-equal (a b)
  "JSON equality: numbers by value (1 = 1.0), objects by key set, arrays in order."
  (cond
    ((eq a b) t)
    ((and (json-number-p a) (json-number-p b)) (= a b))
    ((and (stringp a) (stringp b)) (string= a b))
    ((and (json-object-p a) (json-object-p b))
     (and (= (hash-table-count a) (hash-table-count b))
          (loop for k being the hash-keys of a using (hash-value va)
                always (multiple-value-bind (vb ok) (gethash k b)
                         (and ok (json-equal va vb))))))
    ((and (json-array-p a) (json-array-p b))
     (and (= (length a) (length b))
          (every #'json-equal a b)))
    (t nil)))

(defun json-hash (value)
  "Hash consistent with JSON-EQUAL (used by uniqueItems)."
  (cond
    ((json-number-p value)
     (if (json-integer-p value) (sxhash (round value)) (sxhash (rational value))))
    ((stringp value) (sxhash value))
    ((json-object-p value) (+ 7 (hash-table-count value)))
    ((json-array-p value)
     (let ((h (length value)))
       (loop for x across value for i below 4
             do (setf h (logand most-positive-fixnum (+ (* h 31) (json-hash x)))))
       h))
    (t (sxhash value))))

;;; Instance normalization ---------------------------------------------------

(defun %canonical-p (value)
  (cond
    ((hash-table-p value)
     (and (eq (hash-table-test value) 'equal)
          (loop for k being the hash-keys of value using (hash-value v)
                always (and (stringp k) (%canonical-p v)))))
    ((stringp value) t)
    ((vectorp value) (every #'%canonical-p value))
    ((consp value) nil)
    (t t)))

(defun normalize-json (value)
  "VALUE (json-protocol tree, plist / alist / list input) → JSON tree.
   Returns VALUE itself when it is already canonical."
  (if (%canonical-p value) value (stringify-json value)))

;;; JSON Pointer (RFC 6901) ---------------------------------------------------

(defun escape-pointer-token (token)
  (let ((s (if (stringp token) token (princ-to-string token))))
    (if (or (find #\~ s) (find #\/ s))
        (with-output-to-string (out)
          (loop for c across s
                do (case c
                     (#\~ (write-string "~0" out))
                     (#\/ (write-string "~1" out))
                     (t (write-char c out)))))
        s)))

(defun unescape-pointer-token (string)
  (if (find #\~ string)
      (with-output-to-string (out)
        (loop with i = 0
              with n = (length string)
              while (< i n)
              do (let ((c (char string i)))
                   (cond
                     ((and (char= c #\~) (< (1+ i) n) (char= (char string (1+ i)) #\1))
                      (write-char #\/ out) (incf i 2))
                     ((and (char= c #\~) (< (1+ i) n) (char= (char string (1+ i)) #\0))
                      (write-char #\~ out) (incf i 2))
                     (t (write-char c out) (incf i))))))
      string))

(defun pointer-string (tokens)
  "Reversed-or-not token list → \"/a/0/b\". TOKENS are in document order."
  (if (null tokens)
      ""
      (with-output-to-string (out)
        (dolist (tok tokens)
          (write-char #\/ out)
          (write-string (escape-pointer-token tok) out)))))

(defun parse-pointer (pointer)
  "\"/a/b\" → (\"a\" \"b\"). POINTER is already percent-decoded."
  (if (or (null pointer) (string= pointer ""))
      '()
      (mapcar #'unescape-pointer-token
              (rest (uiop:split-string pointer :separator "/")))))

(defun pointer-step (node token)
  "One RFC 6901 step. Second value NIL when TOKEN does not address NODE."
  (cond
    ((json-object-p node) (gethash token node))
    ((json-array-p node)
     (let ((i (and (plusp (length token))
                   (every #'digit-char-p token)
                   (or (string= token "0") (char/= (char token 0) #\0))
                   (parse-integer token))))
       (if (and i (< i (length node)))
           (values (aref node i) t)
           (values nil nil))))
    (t (values nil nil))))
