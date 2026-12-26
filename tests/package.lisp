(defpackage #:schema-protocol-json/tests
  (:use #:cl #:rove #:schema-protocol #:schema-protocol-json))

(defpackage #:schema-protocol-json/tests.other
  (:documentation "A second home for the class name PET (#46).")
  (:use)
  (:export #:pet))
