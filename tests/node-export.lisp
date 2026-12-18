(in-package #:schema-protocol-json/tests)

;;; Fixtures for the Node cross-check (tests/node/check.mjs).
;;; results/<draft>.json : our flag result per suite test (null = case not run)
;;; emitted/<name>.<draft>.json : schemas emitted by EMIT, meta-validated in Node
;;; Regenerate with (schema-protocol-json/tests::write-node-fixtures).

(defschema %node-address ()
  (street string :min-length 1)
  (zip string :min-length 5 :max-length 5))

(defschema %node-user ()
  (name string :min-length 1 :max-length 80)
  (age integer :minimum 0 :optional t :default 0)
  (email string :format :email :optional t)
  (address %node-address)
  (tags (vector string) :min-length 1)
  (color (member :red :blue))
  (note (or :null string) :optional t)
  (:extra :forbid))

(defschema %node-shape ()
  (kind keyword)
  (:tag kind))

(defschema %node-circle (%node-shape)
  (kind (eql :circle) :default :circle)
  (r number :minimum 0))

(defschema %node-square (%node-shape)
  (kind (eql :square) :default :square)
  (side number))

(defparameter *node-emitted* '(%node-user %node-address %node-shape))
(defparameter *node-drafts* (reverse (mapcar #'cdr *suite-drafts*)))

(defun node-dir ()
  (asdf:system-relative-pathname "schema-protocol-json" "tests/node/fixtures/"))

(defun %suite-flags (path version draft)
  "One entry per case: vector of booleans, or :NULL when the case is not run
   (incompatible, or a format-assertion case)."
  (let ((doc (json-protocol:decode (uiop:read-file-string path :external-format :utf-8))))
    (map 'vector
         (lambda (tc)
           (let ((tags (coerce (gethash "tags" tc #()) 'list)))
             (if (or (not (compatible-p (gethash "compatibility" tc) version))
                     (member "format-assertion" tags :test #'string=))
                 :null
                 (let ((validator
                         (handler-case
                             (let ((registry (make-schema-registry))
                                   (ext (gethash "externalSchemas" tc)))
                               (when (hash-table-p ext)
                                 (maphash (lambda (uri schema)
                                            (register-schema uri schema :registry registry
                                                                        :draft draft))
                                          ext))
                               (compile-validator (gethash "schema" tc)
                                                  :draft draft :registry registry))
                           (error () nil))))
                   (map 'vector
                        (lambda (test)
                          (if (null validator)
                              "error"
                              (handler-case
                                  (if (valid-instance-p validator (gethash "data" test)) t nil)
                                (error () "error"))))
                        (gethash "tests" tc))))))
         (gethash "tests" doc))))

(defun node-fixtures ()
  "Alist relative path → JSON value."
  (let* ((root (suite-dir))
         (required (directory (merge-pathnames "*.json" root)))
         (optional (remove-if (lambda (path)
                                (uiop:string-prefix-p "format" (file-namestring path)))
                              (directory (merge-pathnames "optional/*.json" root))))
         (out '()))
    (loop for (version . draft) in *suite-drafts*
          for table = (make-hash-table :test #'equal)
          do (flet ((record-file (path prefix)
                      (setf (gethash (concatenate 'string prefix (file-namestring path)) table)
                            (%suite-flags path version draft))))
               (dolist (path required) (record-file path ""))
               (dolist (path optional) (record-file path "optional/")))
             (push (cons (format nil "results/~(~A~).json" draft) table) out))
    (dolist (name *node-emitted*)
      (dolist (draft *node-drafts*)
        (push (cons (format nil "emitted/~(~A~).~(~A~).json" (string-left-trim "%" (symbol-name name)) draft)
                    (wire-json (emit name :draft draft)))
              out)))
    (nreverse out)))

(defun %fixture-text (rel value)
  (format nil "~A~%" (if (uiop:string-prefix-p "results/" rel)
                         (json-protocol:encode value :sort-keys t :ensure-ascii nil)
                         (json-protocol:encode value :indent 2 :sort-keys t :ensure-ascii nil))))

(defun write-node-fixtures ()
  (loop for (rel . value) in (node-fixtures)
        for path = (merge-pathnames rel (node-dir))
        do (ensure-directories-exist path)
           (with-open-file (s path :direction :output :if-exists :supersede
                                   :external-format :utf-8)
             (write-string (%fixture-text rel value) s))))

(deftest node-fixtures-current
  ;; the Node cross-check reads these files; stale ones would compare old results
  (loop for (rel . value) in (node-fixtures)
        for path = (merge-pathnames rel (node-dir))
        do (ok (and (probe-file path)
                    (json-equal value (json-protocol:decode
                                       (uiop:read-file-string path :external-format :utf-8))))
               (format nil "~A is current (else run write-node-fixtures)" rel))))

(defun bench-validate (&key (n 200000))
  "Compile once, validate N times; same schema and instances as tests/node/bench.mjs.
   cl-repo run -- sbcl --eval '(asdf:load-system \"schema-protocol-json/tests\")' \\
     --eval '(schema-protocol-json/tests::bench-validate)'"
  (flet ((read-fixture (rel)
           (json-protocol:decode (uiop:read-file-string (merge-pathnames rel (node-dir))
                                                        :external-format :utf-8))))
    (let* ((validator (compile-validator (read-fixture "emitted/node-user.2020-12.json")))
           (instances (read-fixture "bench/instances.json"))
           (valid 0))
      (dotimes (i 1000) (valid-instance-p validator (aref instances (mod i 2))))
      (let ((start (get-internal-real-time)))
        (dotimes (i n)
          (when (valid-instance-p validator (aref instances (mod i 2))) (incf valid)))
        (let ((ms (/ (* 1000.0 (- (get-internal-real-time) start)) internal-time-units-per-second)))
          (format t "~&schema-protocol-json (~A ~A): ~D validations in ~,1F ms, ~,2F us each (~D valid)~%"
                  (lisp-implementation-type) (lisp-implementation-version) n ms (/ (* ms 1000) n) valid)
          ms)))))
