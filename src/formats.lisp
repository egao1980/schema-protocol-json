(in-package #:schema-protocol-json)

;;; "format": an annotation by default. With :format-assertion (or the
;;; 2020-12 format-assertion vocabulary) the checkers below assert.
;;; Checkers take the instance and return true for non-strings.

(defvar *format-checkers* (make-hash-table :test #'equal)
  "Format name → predicate (instance → boolean).")

(defun find-format-checker (name)
  (values (gethash name *format-checkers*)))

(defun register-format-checker (name predicate)
  "Install PREDICATE (string → boolean) for format NAME. Non-strings always pass."
  (setf (gethash name *format-checkers*)
        (lambda (instance)
          (or (not (stringp instance))
              (and (funcall predicate instance) t)))))
