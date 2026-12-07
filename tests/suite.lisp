(in-package #:schema-protocol-json/tests)

;;; Official JSON-Schema-Test-Suite runner (tests/suite/PIN).
;;;
;;; Required = validation/tests/*.json minus format-assertion cases.
;;; Optional = validation/tests/optional/*.json plus the format-assertion
;;; cases (run with :format-assertion t). Known gaps live in *SUITE-SKIPS*.

(defparameter *suite-drafts* '((2020 . :2020-12) (2019 . :2019-09)
                               (7 . :draft-07) (6 . :draft-06) (4 . :draft-04)))

(defparameter *suite-skips* '()
  "List of (version file case-description test-description reason). NIL matches any.")

(defun suite-dir ()
  (asdf:system-relative-pathname "schema-protocol-json" "tests/suite/validation/tests/"))

(defun compatible-p (compat version)
  "README pseudocode: constraints are a disjunction of ranges, smallest first."
  (if (null compat)
      t
      (let ((ok t))
        (dolist (raw (uiop:split-string compat :separator ",") ok)
          (let* ((c (string-trim " " raw))
                 (op (cond ((uiop:string-prefix-p "<=" c) "<=")
                           ((uiop:string-prefix-p "=" c) "=")
                           (t "")))
                 (v (parse-integer c :start (length op))))
            (setf ok (cond ((string= op "") (>= version v))
                           ((string= op "<=") (<= version v))
                           (t (= version v))))
            (when (<= version v) (return ok)))))))

(defun %skip-reason (version file case test)
  (loop for (v f c d reason) in *suite-skips*
        when (and (or (null v) (eql v version))
                  (or (null f) (string= f file))
                  (or (null c) (string= c case))
                  (or (null d) (string= d test)))
          return reason))

(defstruct (file-result (:conc-name fr-))
  file (pass 0) (fail 0) (skip 0) (failures '()))

(defun run-suite-file (path version draft &key optional)
  "Run one suite file for VERSION. Returns (values required-result optional-result)."
  (let* ((file (if optional
                   (concatenate 'string "optional/" (file-namestring path))
                   (file-namestring path)))
         (doc (json-protocol:decode (uiop:read-file-string path :external-format :utf-8)))
         (req (make-file-result :file file))
         (opt (make-file-result :file (concatenate 'string file " [format-assertion]"))))
    (loop for tc across (gethash "tests" doc)
          for compat = (gethash "compatibility" tc)
          for tags = (coerce (gethash "tags" tc #()) 'list)
          for assertion = (member "format-assertion" tags :test #'string=)
          for result = (if (and assertion (not optional)) opt req)
          when (compatible-p compat version)
            do (let* ((case-desc (gethash "description" tc))
                      (validator
                        (handler-case
                            (let ((registry (make-schema-registry)))
                              (let ((ext (gethash "externalSchemas" tc)))
                                (when (hash-table-p ext)
                                  (maphash (lambda (uri schema)
                                             (register-schema uri schema :registry registry
                                                                         :draft draft))
                                           ext)))
                              (compile-validator (gethash "schema" tc)
                                                 :draft draft :registry registry
                                                 :format-assertion (and assertion t)))
                          (error (e) e))))
                 (loop for test across (gethash "tests" tc)
                       for desc = (gethash "description" test)
                       for expected = (gethash "valid" test)
                       for reason = (%skip-reason version file case-desc desc)
                       do (if reason
                              (incf (fr-skip result))
                              (let ((got (if (typep validator 'error)
                                             validator
                                             (handler-case
                                                 (valid-instance-p validator (gethash "data" test))
                                               (error (e) e)))))
                                (if (and (not (typep got 'error))
                                         (eq (and got t) (and expected t)))
                                    (incf (fr-pass result))
                                    (progn
                                      (incf (fr-fail result))
                                      (push (list case-desc desc expected
                                                  (if (typep got 'error)
                                                      (princ-to-string got)
                                                      got))
                                            (fr-failures result)))))))))
    (values req opt)))

(defun run-json-suite (version &key (optional t))
  "Run the suite for VERSION (2020 2019 7 6 4). Returns (values required optional),
   lists of FILE-RESULT."
  (let ((draft (cdr (assoc version *suite-drafts*)))
        (required '())
        (opts '()))
    (dolist (path (directory (merge-pathnames "*.json" (suite-dir))))
      (multiple-value-bind (req opt) (run-suite-file path version draft)
        (push req required)
        (push opt opts)))
    (when optional
      (dolist (path (directory (merge-pathnames "optional/*.json" (suite-dir))))
        (push (run-suite-file path version draft :optional t) opts)))
    (flet ((keep (list) (remove-if (lambda (r) (zerop (+ (fr-pass r) (fr-fail r) (fr-skip r))))
                                   (sort list #'string< :key #'fr-file))))
      (values (keep required) (keep opts)))))

(defun %totals (results)
  (list (reduce #'+ results :key #'fr-pass)
        (reduce #'+ results :key #'fr-fail)
        (reduce #'+ results :key #'fr-skip)))

(defun suite-report (&key (stream *standard-output*) (versions '(2020 2019 7 6 4)) details)
  "Print per-draft, per-file pass counts. Returns an alist version → totals."
  (let ((summary '()))
    (dolist (v versions)
      (multiple-value-bind (req opt) (run-json-suite v)
        (destructuring-bind (rp rf rs) (%totals req)
          (destructuring-bind (op of os) (%totals opt)
            (push (list v rp rf rs op of os) summary)
            (format stream "~&== ~A: required ~D/~D (~D skipped), optional ~D/~D (~D skipped)~%"
                    (cdr (assoc v *suite-drafts*)) rp (+ rp rf) rs op (+ op of) os)
            (dolist (r (append req opt))
              (when (or details (plusp (fr-fail r)))
                (format stream "   ~A: ~D/~D~@[ skip ~D~]~%" (fr-file r) (fr-pass r)
                        (+ (fr-pass r) (fr-fail r))
                        (and (plusp (fr-skip r)) (fr-skip r))))
              (when (and details (member details '(:failures)))
                (loop for (c d e g) in (reverse (fr-failures r))
                      do (format stream "      - ~A / ~A: expected ~A got ~A~%" c d e g))))))))
    (nreverse summary)))
