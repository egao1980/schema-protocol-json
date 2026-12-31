(in-package #:schema-protocol-json/tests)

;;; #54: the library depends on unicode-protocol; the application chooses the backend.

(defun %dependency-name (dependency)
  (cond ((atom dependency) (string-downcase dependency))
        ((eq (first dependency) :version) (%dependency-name (second dependency)))
        ((eq (first dependency) :feature)
         (and (uiop:featurep (second dependency))
              (%dependency-name (third dependency))))))

(defun %dependency-closure (system)
  "Names of every system SYSTEM depends on, directly or not."
  (let ((seen '()))
    (labels ((walk (name)
               (let ((system (asdf:find-system name nil)))
                 (when system
                   (dolist (dependency (asdf:system-depends-on system))
                     (let ((name (%dependency-name dependency)))
                       (when (and name (not (member name seen :test #'string=)))
                         (push name seen)
                         (walk name))))))))
      (walk system))
    seen))

(defun %backend-system-p (name)
  (or (search "-backend-" name)
      (member name '("cl-stack-unicode" "cl-stack-icu") :test #'string=)))

(deftest-parametrize no-backend-in-the-dependencies
    ((system)
     ("schema-protocol-json")
     ("schema-protocol-json/formats")
     ("schema-protocol-json/http"))
  (ok (null (remove-if-not #'%backend-system-p (%dependency-closure system)))))

(defun call-without-unicode-backend (thunk)
  "THUNK in an image where no Unicode backend is registered."
  (let ((backends (unicode-protocol:unicode-backends)))
    (unwind-protect
         (let ((unicode-protocol:*unicode-backend* nil))
           (mapc #'unicode-protocol:unregister-unicode-backend backends)
           (funcall thunk))
      (mapc #'unicode-protocol:register-unicode-backend backends))))

(defmacro without-unicode-backend (&body body)
  `(call-without-unicode-backend (lambda () ,@body)))

(defun %outcome (thunk)
  "What THUNK returns, or :UNAVAILABLE / :BAD-PATTERN for the two conditions."
  (handler-case (funcall thunk)
    (json-schema-unicode-unavailable () :unavailable)
    (json-schema-regex-error () :bad-pattern)))

(defun %pattern-valid-p (pattern value)
  (valid-instance-p (compile-validator (list :pattern pattern)) value))

;;; (pattern value with-backend without-backend)
(deftest-parametrize pattern-without-a-backend
    ((pattern value with without)
     ("^\\w+$" "abc" t t)
     ("^[^\\D]+$" "123" t t)
     ("^\\s$" " " t t)
     ("^\\S$" " " nil nil)
     ("^\\u{e9}$" "é" t t)
     ("^\\p{L}+$" "abc" t :unavailable)
     ("^\\p{L}+$" "123" nil :unavailable)
     ("^\\P{L}+$" "123" t :unavailable)
     ("^[\\p{Lu}_]+$" "A_" t :unavailable)
     ("^\\p{Script=Greek}+$" "α" t :unavailable)
     ("\\p{Nonsense}" "a" :bad-pattern :bad-pattern))
  (flet ((outcome () (%outcome (lambda () (%pattern-valid-p pattern value)))))
    (ok (eq with (outcome)))
    (ok (eq without (without-unicode-backend (outcome))))))

(deftest pattern-of-a-class-without-a-backend
  (let ((schema (%json "{\"title\":\"NoBackendName\",\"type\":\"object\",
                         \"properties\":{\"n\":{\"type\":\"string\",\"pattern\":\"^\\\\p{L}+$\"}}}")))
    (ok (eq :unavailable
            (without-unicode-backend (%outcome (lambda () (compile-schema schema))))))))

(deftest unicode-unavailable-condition
  (without-unicode-backend
    (let ((condition (handler-case (compile-validator '(:pattern "\\p{L}"))
                       (json-schema-unicode-unavailable (c) c))))
      (ok (typep condition 'json-schema-error))
      (ok (not (typep condition 'json-schema-invalid-schema)) "the schema is not at fault")
      (ok (equal "\\p{L}" (json-schema-unicode-unavailable-feature condition)))
      (ok (search "cl-stack-unicode" (princ-to-string condition)))))
  (testing "use-value supplies the predicate"
    (let ((validator (without-unicode-backend
                       (handler-bind ((json-schema-unicode-unavailable
                                        (lambda (c) (use-value #'alpha-char-p c))))
                         (compile-validator '(:pattern "^\\p{L}+$"))))))
      (ok (valid-instance-p validator "abc"))
      (ng (valid-instance-p validator "123"))))
  (testing "a resolver of the caller needs no backend"
    (let ((*regex-property-resolver* (lambda (name)
                                       (and (string= name "L") #'alpha-char-p))))
      (ok (without-unicode-backend (%pattern-valid-p "^\\p{L}+$" "abc"))))))

;;; (format value with-backend without-backend)
(deftest-parametrize format-without-a-backend
    ((format value with without)
     ("hostname" "example.com" t t)
     ("hostname" "ab--cd.example" t t)
     ("hostname" "a b" nil nil)
     ("hostname" "-a.example" nil nil)
     ("hostname" "xn--ll-0ea" t :unavailable)
     ("hostname" "bücher.de" nil nil)
     ("idn-hostname" "example.com" t t)
     ("idn-hostname" "ab--cd.example" nil nil)
     ("idn-hostname" "example." nil nil)
     ("idn-hostname" "bücher.de" t :unavailable)
     ("email" "a@example.com" t t)
     ("idn-email" "a@bücher.de" t t)
     ("date" "2026-12-31" t t)
     ("uri" "http://example.com/" t t)
     ("regex" "^\\w$" t t)
     ("regex" "^\\p{L}$" t t)
     ("regex" "\\p{Nonsense}" nil nil)
     ("regex" "^\\p{Script=Greek}$" t :unavailable))
  (flet ((outcome () (%outcome (lambda () (%fmt-valid-p format value)))))
    (ok (eq with (outcome)))
    (ok (eq without (without-unicode-backend (outcome))))))

(deftest format-use-value
  (without-unicode-backend
    (dolist (answer '(t nil))
      (ok (eq answer
              (handler-bind ((json-schema-unicode-unavailable
                               (lambda (c) (use-value answer c))))
                (%fmt-valid-p "idn-hostname" "bücher.de")))))))
