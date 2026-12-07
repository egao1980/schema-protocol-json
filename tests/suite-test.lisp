(in-package #:schema-protocol-json/tests)

;;; Required suite tests must all pass; optional results are only reported.

(defun %required-failures (version)
  (let ((req (run-json-suite version :optional nil)))
    (values (reduce #'+ req :key #'fr-fail)
            (reduce #'+ req :key #'fr-pass)
            req)))

(defmacro def-suite-test (name version)
  `(deftest ,name
     (multiple-value-bind (failures passes results) (%required-failures ,version)
       (format t "~&  ~A required: ~D passed, ~D failed~%" ',name passes failures)
       (dolist (r results)
         (when (plusp (fr-fail r))
           (format t "    ~A: ~D/~D~%" (fr-file r) (fr-pass r) (+ (fr-pass r) (fr-fail r)))
           (loop for (c d) in (fr-failures r)
                 do (format t "      - ~A / ~A~%" c d))))
       (ok (plusp passes))
       (ok (zerop failures)))))

(def-suite-test suite-2020-12 2020)
(def-suite-test suite-2019-09 2019)
(def-suite-test suite-draft-07 7)
(def-suite-test suite-draft-06 6)
(def-suite-test suite-draft-04 4)

(deftest suite-report-table
  ;; per-draft, per-file counts (required + optional) for the log / README
  (let ((summary (suite-report :details t)))
    (ok (= 5 (length summary)))))
