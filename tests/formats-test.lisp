(in-package #:schema-protocol-json/tests)

(defun %fmt-valid-p (format value)
  (valid-instance-p (compile-validator (%json (format nil "{\"format\":~S}" format))
                                       :format-assertion t)
                    value))

(deftest format-assertion-checkers
  (ok (%fmt-valid-p "ipv4" "192.168.0.1"))
  (ng (%fmt-valid-p "ipv4" "256.0.0.1"))
  (ok (%fmt-valid-p "ipv6" "::1"))
  (ng (%fmt-valid-p "ipv6" "12345::"))
  (ok (%fmt-valid-p "date-time" "1963-06-19T08:30:06.283185Z"))
  (ng (%fmt-valid-p "date-time" "06/19/1963 08:30:06 PST"))
  (ok (%fmt-valid-p "date" "1963-06-19"))
  (ok (%fmt-valid-p "time" "08:30:06Z"))
  (ng (%fmt-valid-p "time" "08:30:06"))
  (ok (%fmt-valid-p "email" "joe.bloggs@example.com"))
  (ng (%fmt-valid-p "email" "Joe <joe@example.com>"))
  (ok (%fmt-valid-p "hostname" "www.example.com"))
  (ng (%fmt-valid-p "hostname" "-a-host-name-that-starts-with--"))
  (ok (%fmt-valid-p "idn-hostname" "실례.테스트"))
  (ok (%fmt-valid-p "uri" "http://example.com/a?b#c"))
  (ng (%fmt-valid-p "uri" "/relative"))
  (ok (%fmt-valid-p "uri-reference" "/relative"))
  (ok (%fmt-valid-p "json-pointer" "/a~1b"))
  (ng (%fmt-valid-p "json-pointer" "a"))
  (ok (%fmt-valid-p "relative-json-pointer" "1/a"))
  (ok (%fmt-valid-p "relative-json-pointer" "0#"))
  (ng (%fmt-valid-p "relative-json-pointer" "01/a"))
  (ok (%fmt-valid-p "regex" "^a+$"))
  (ng (%fmt-valid-p "regex" "(abc"))
  (ok (%fmt-valid-p "uuid" "2eb8aa08-aa98-11ea-b4aa-73b441d16380"))
  (ng (%fmt-valid-p "uuid" "2eb8aa08aa9811eab4aa73b441d16380"))
  ;; non-strings always pass; unknown formats pass
  (ok (%fmt-valid-p "ipv4" 12))
  (ok (%fmt-valid-p "no-such-format" "x")))

(deftest format-assertion-vocabulary
  ;; 2020-12 meta-schema with the format-assertion vocabulary asserts by itself
  (let ((registry (make-schema-registry)))
    (register-schema "https://example.com/meta-fa"
                     (%json "{\"$schema\":\"https://json-schema.org/draft/2020-12/schema\",\"$id\":\"https://example.com/meta-fa\",\"$vocabulary\":{\"https://json-schema.org/draft/2020-12/vocab/core\":true,\"https://json-schema.org/draft/2020-12/vocab/format-assertion\":true}}")
                     :registry registry)
    (let ((v (compile-validator (%json "{\"$schema\":\"https://example.com/meta-fa\",\"format\":\"ipv4\"}")
                                :registry registry)))
      (ok (valid-instance-p v "127.0.0.1"))
      (ng (valid-instance-p v "x")))))

;;; HTTP resolver over a mock http-protocol backend

(defclass %schema-backend (http-protocol:http-backend)
  ((hits :initform 0 :accessor %hits)))

(defmethod http-protocol:send ((backend %schema-backend) client request &key)
  (declare (ignore client))
  (incf (%hits backend))
  (let ((url (http-protocol:http-request-url request)))
    (make-instance 'http-protocol:http-response
                   :status (if (search "missing" url) 404 200)
                   :headers (make-hash-table :test #'equal)
                   :body (http-protocol:coerce-to-octets "{\"type\":\"integer\"}")
                   :url url)))

(deftest http-resolver
  (let* ((backend (make-instance '%schema-backend))
         (http-protocol:*http-backend* backend)
         (schema (%json "{\"items\":{\"$ref\":\"https://schemas.example.com/int.json\"}}")))
    ;; offline by default
    (ok (signals (compile-validator schema) 'json-schema-ref-error))
    (ok (zerop (%hits backend)))
    (let ((v (compile-validator schema :resolver (make-http-resolver))))
      (ok (valid-instance-p v #(1 2)))
      (ng (valid-instance-p v #(1 "x")))
      (ok (= 1 (%hits backend))))
    ;; host allow-list
    (ok (signals (compile-validator schema :resolver (make-http-resolver
                                                      :allowed-hosts '("other.example.com")))
                 'json-schema-ref-error))
    ;; HTTP errors become ref errors
    (ok (signals (compile-validator (%json "{\"$ref\":\"https://schemas.example.com/missing.json\"}")
                                    :resolver (make-http-resolver))
                 'json-schema-ref-error))
    ;; size cap
    (ok (signals (compile-validator schema :resolver (make-http-resolver :max-bytes 4))
                 'json-schema-limit-error))))
