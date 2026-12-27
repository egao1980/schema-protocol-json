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

(deftest format-date-time-strict
  ;; #21: datetime-protocol 0.7.0 strict RFC 3339, full-time, duration
  (ng (%fmt-valid-p "date-time" "1985-04-12T23:20:50+0130") "no basic offset")
  (ng (%fmt-valid-p "date-time" "1985-04-12 23:20:50Z") "no space separator")
  (ok (%fmt-valid-p "date-time" "1998-12-31T23:59:60Z") "leap second")
  (ok (%fmt-valid-p "date-time" "2022-07-08T00:14:07Z[Europe/London]") "RFC 9557 zone")
  (ok (%fmt-valid-p "date-time" "2022-07-08T00:14:07Z[u-ca=chinese]") "RFC 9557 tag")
  (ok (%fmt-valid-p "date-time" "2022-07-08T00:14:07Z[Mars/Olympus]")
      "unknown but well-formed zone name")
  (ng (%fmt-valid-p "date-time" "2022-07-08T00:14:07Z[]") "empty suffix")
  (ok (%fmt-valid-p "time" "23:59:60Z") "leap second time")
  (ng (%fmt-valid-p "time" "08:30:06+0130") "time needs a colon offset")
  (ng (%fmt-valid-p "time" "08:30:06Z[Europe/London]") "no suffix on a time")
  (ok (%fmt-valid-p "duration" "P1Y2M3DT4H5M6S"))
  (ok (%fmt-valid-p "duration" "P2W"))
  (ng (%fmt-valid-p "duration" "P1Y2D") "units in a run")
  (ng (%fmt-valid-p "duration" "PT0.5S") "no fraction")
  (ng (%fmt-valid-p "duration" "P")))

(deftest format-hostname-idna-options
  ;; #20: cl-stack-idna 0.2.0 options per format
  (ok (%fmt-valid-p "hostname" "ab--cd.example") "RFC 1123 LDH label")
  (ng (%fmt-valid-p "hostname" "example.") "trailing dot")
  (ng (%fmt-valid-p "hostname" "xn--al-0ea") "CONTEXTO in an A-label")
  (ok (%fmt-valid-p "hostname" "xn--ll-0ea"))
  (ng (%fmt-valid-p "idn-hostname" (format nil "a~Cl" (code-char #xB7))) "CONTEXTO middle dot")
  (ok (%fmt-valid-p "idn-hostname" (format nil "l~Cl" (code-char #xB7))))
  (ng (%fmt-valid-p "idn-hostname" (format nil "~C" (code-char #x30FB))) "lone katakana middle dot")
  (dolist (stop '(#x2E #x3002 #xFF0E #xFF61))
    (ng (%fmt-valid-p "idn-hostname" (format nil "example~C" (code-char stop)))
        (format nil "trailing U+~4,'0X" stop))))

(deftest format-hostname-ldh
  ;; #29: hostname labels are letters, digits and hyphens, 1-63 long, 253 in all
  (dolist (s '("example.com:80" "exa/mple.com" "ex ample.com" "exam!ple.com"
               "not_a_valid_host_name" "exa_mple.com" "a..b" ".a" "a."))
    (ng (%fmt-valid-p "hostname" s) s))
  (let ((l63 (make-string 63 :initial-element #\a)))
    (ok (%fmt-valid-p "hostname" (format nil "~A.com" l63)))
    (ng (%fmt-valid-p "hostname" (format nil "a~A.com" l63)))
    (ok (%fmt-valid-p "hostname" (format nil "~A.~A.~A.~A" l63 l63 l63 (subseq l63 0 61))))
    (ng (%fmt-valid-p "hostname" (format nil "~A.~A.~A.~A" l63 l63 l63 (subseq l63 0 62)))))
  (ok (%fmt-valid-p "hostname" "a-1.B2.example"))
  (ok (%fmt-valid-p "hostname" "xn--ll-0ea")))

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

(defclass %redirect-backend (http-protocol:http-backend)
  ((requests :initform '() :accessor %requests)))

(defun %mock-response (url status &key location (body ""))
  (let ((headers (make-hash-table :test #'equal)))
    (when location (setf (gethash "location" headers) location))
    (make-instance 'http-protocol:http-response
                   :status status :headers headers :url url
                   :body (http-protocol:make-octet-input-stream
                          (http-protocol:coerce-to-octets body)))))

(defmethod http-protocol:send ((backend %redirect-backend) client request &key)
  (declare (ignore client))
  (push request (%requests backend))
  (let ((url (http-protocol:http-request-url request)))
    (cond
      ((search "/hop.json" url) (%mock-response url 302 :location "/int.json"))
      ((search "/evil.json" url)
       (%mock-response url 302 :location "http://169.254.169.254/latest/meta-data"))
      ((search "/loop.json" url) (%mock-response url 301 :location url))
      ((search "/big.json" url)
       (%mock-response url 200 :body (make-string 100000 :initial-element #\Space)))
      (t (%mock-response url 200 :body "{\"type\":\"integer\"}")))))

(deftest http-resolver-redirects-and-limits
  ;; #32: every hop is checked, the body is read under the cap, a timeout is set
  (let* ((backend (make-instance '%redirect-backend))
         (http-protocol:*http-backend* backend)
         (allow '("schemas.example.com")))
    (flet ((ref (path) (%json (format nil "{\"$ref\":\"~A\"}" path)))
           (requests () (prog1 (%requests backend) (setf (%requests backend) '()))))
      (ok (valid-instance-p (compile-validator (ref "https://schemas.example.com/hop.json")
                                               :resolver (make-http-resolver :allowed-hosts allow))
                            1))
      (let ((reqs (requests)))
        (ok (= 2 (length reqs)))
        (ok (every (lambda (q) (eql 0 (http-protocol:http-request-max-redirects q))) reqs))
        (ok (every #'http-protocol:http-request-timeout reqs)))
      ;; a redirect off the allow-list: refused, the second request never made
      (ok (signals (compile-validator (ref "https://schemas.example.com/evil.json")
                                      :resolver (make-http-resolver :allowed-hosts allow))
                   'json-schema-ref-error))
      (ok (= 1 (length (requests))))
      ;; no allow-list: loopback / link-local / private literals are refused
      (ok (signals (compile-validator (ref "https://schemas.example.com/evil.json")
                                      :resolver (make-http-resolver))
                   'json-schema-ref-error))
      (ok (= 1 (length (requests))))
      (dolist (uri '("http://169.254.169.254/x.json" "http://127.0.0.1:8080/x.json"
                     "http://[::1]/x.json" "http://10.0.0.1/x.json"))
        (ok (signals (compile-validator (ref uri) :resolver (make-http-resolver))
                     'json-schema-ref-error)
            uri))
      (ok (null (requests)))
      ;; asked for: private literals allowed
      (ok (valid-instance-p (compile-validator (ref "http://127.0.0.1:8080/x.json")
                                               :resolver (make-http-resolver
                                                          :allow-private-addresses t))
                            1))
      (requests)
      ;; redirect loop
      (ok (signals (compile-validator (ref "https://schemas.example.com/loop.json")
                                      :resolver (make-http-resolver :allowed-hosts allow))
                   'json-schema-ref-error))
      (ok (<= (length (requests)) 6))
      ;; size cap while reading
      (ok (signals (compile-validator (ref "https://schemas.example.com/big.json")
                                      :resolver (make-http-resolver :max-bytes 1000))
                   'json-schema-limit-error)))))

(deftest http-resolver-address-forms
  ;; #36: numeric hosts resolvers read as addresses, scoped and embedded IPv6, special ranges
  (let* ((backend (make-instance '%redirect-backend))
         (http-protocol:*http-backend* backend))
    (flet ((ref (host) (%json (format nil "{\"$ref\":\"http://~A/x.json\"}" host))))
      (dolist (host '("127.1" "2130706433" "0x7f.0.0.1" "0177.0.0.1" "127.0.0.1."
                      "[fe80::1%25en0]" "[2001:db8::1%25eth0]" "0.1.2.3" "100.64.0.1"
                      "255.255.255.255" "224.0.0.1" "[::127.0.0.1]" "[64:ff9b::7f00:1]"
                      "[2002:7f00:1::]" "[2002:a00:1::]" "[fd00::1]" "[ff02::1]"
                      "[::ffff:127.0.0.1]" "[::ffff:7f00:1]"))
        (ok (signals (compile-validator (ref host) :resolver (make-http-resolver))
                     'json-schema-ref-error)
            host))
      (ok (null (%requests backend)))
      ;; public literals and names still go out
      (dolist (host '("93.184.215.14" "[2606:2800:21f:cb07:6820:80da:af6b:8b2c]"
                      "[64:ff9b::5db8:d70e]" "cafe.be" "schemas.example.com"))
        (ok (valid-instance-p (compile-validator (ref host) :resolver (make-http-resolver)) 1)
            host))
      ;; asked for: numeric forms allowed too
      (ok (valid-instance-p (compile-validator (ref "127.1")
                                               :resolver (make-http-resolver
                                                          :allow-private-addresses t))
                            1)))))

(deftest http-resolver-asks-ip-global-p
  ;; #49: IANA's registries through IP-PROTOCOL:IP-GLOBAL-P
  (let* ((backend (make-instance '%redirect-backend))
         (http-protocol:*http-backend* backend))
    (dolist (host '("[2002:5db8:d70e::1]" "192.88.99.1" "192.0.2.1" "[4000::1]" "[3fff::1]"
                    "[64:ff9b::a9fe:a9fe]" "[64:ff9b:1::1]" "[2001:0:a00:1::1]"))
      (ok (signals (compile-validator (%json (format nil "{\"$ref\":\"http://~A/x.json\"}" host))
                                      :resolver (make-http-resolver))
                   'json-schema-ref-error)
          host))
    (ok (null (%requests backend)))))
