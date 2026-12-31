(in-package #:schema-protocol-json)

;;; Built-in "format" checkers (system schema-protocol-json/formats).
;;; Each format goes through the stack library that owns the syntax:
;;;   date-time date time duration   datetime-protocol
;;;   ipv4 ipv6                ip-protocol
;;;   hostname idn-hostname    cl-stack-idna (UTS #46 / IDNA2008)
;;;   email idn-email          mail-protocol (RFC 5322 addr-spec)
;;;   uri uri-reference iri*   quri
;;;   json-pointer, relative-json-pointer   json-patch
;;;   regex                    this package's ECMA-262 translation
;;; No checker yet (annotation only): uri-template.
;;; Gaps in the owning libraries are tracked as issues there (see README).

(defmacro %parses-p (form &rest conditions)
  "T when FORM returns without signalling one of CONDITIONS (default ERROR)."
  `(handler-case (progn ,form t)
     (,(if conditions `(or ,@conditions) 'error) () nil)))

(defun %ascii-only-p (string)
  (every (lambda (c) (< (char-code c) 128)) string))

;;; date / time ---------------------------------------------------------------

(defun %check-date-time (string)
  ;; strict RFC 3339 (T separator, colon offset) plus RFC 9557 suffixes;
  ;; an unknown but well-formed zone name is still valid syntax
  (%parses-p (handler-bind ((datetime-protocol:zone-suffix-not-found
                              #'datetime-protocol:use-offset-zone))
               (datetime-protocol:parse-rfc3339 string :strict t))))

(defun %check-date (string)
  (%parses-p (datetime-protocol:parse-iso-date string)))

(defun %check-time (string)
  ;; RFC 3339 full-time. Leap seconds stay valid: the suite refuses them
  ;; only for the draft after 2020-12 (compatibility 9999).
  (%parses-p (datetime-protocol:parse-rfc3339-time string)))

(defun %check-duration (string)
  ;; RFC 3339 Appendix A duration
  (%parses-p (datetime-protocol:parse-iso-duration string :strict t)))

;;; network ---------------------------------------------------------------------

(defun %check-ipv4 (string)
  (handler-case (ip-protocol:ipv4-address-p (ip-protocol:parse-ip string))
    (error () nil)))

(defun %check-ipv6 (string)
  (handler-case (ip-protocol:ipv6-address-p (ip-protocol:parse-ip string))
    (error () nil)))

(defun %trailing-stop-p (string)
  "STRING ends with a full stop UTS #46 maps to \".\" (ICU accepts it)."
  (and (plusp (length string))
       (member (char-code (char string (1- (length string))))
               '(#x2E #x3002 #xFF0E #xFF61))))

(defun %idna-name-p (format string &rest options)
  "STRING converts with cl-stack-idna. A name that needs Unicode data when no
backend is loaded is neither valid nor invalid: JSON-SCHEMA-UNICODE-UNAVAILABLE."
  (handler-case (progn (apply #'cl-stack-idna:to-ascii string :check-contexto-p t options) t)
    (cl-stack-idna:idna-error () nil)
    (error ()
      (and (not (%unicode-backend-p))
           (%unicode-unavailable (format nil "format ~S of ~S" format string))))))

(defun %check-idn-hostname (string)
  (and (plusp (length string))
       (not (%trailing-stop-p string))
       (%idna-name-p "idn-hostname" string)))

(defun %ldh-label-p (label)
  "RFC 1123 label: 1-63 letters, digits and hyphens, no hyphen at either end."
  (and (<= 1 (length label) 63)
       (every (lambda (c)
                (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (char= c #\-)))
              label)
       (char/= #\- (char label 0))
       (char/= #\- (char label (1- (length label))))))

(defun %check-hostname (string)
  ;; LDH labels checked here (#29): cl-stack-idna's to-ascii lets ports,
  ;; slashes and spaces through; "--" in positions 3-4 is fine; A-labels
  ;; are still decoded and checked
  (and (<= 1 (length string) 253)
       (every #'%ldh-label-p (uiop:split-string string :separator "."))
       (%idna-name-p "hostname" string :check-hyphens-p nil)))

(defun %check-idn-email (string)
  (handler-case
      (multiple-value-bind (addr-spec name) (mail-protocol:parse-address string)
        (and (null name) (string= addr-spec string)))
    (error () nil)))

(defun %check-email (string)
  (and (%ascii-only-p string) (%check-idn-email string)))

;;; URI ---------------------------------------------------------------------------

(defun %check-uri-reference (string)
  (%parses-p (quri:uri string)))

(defun %check-uri (string)
  (and (%ascii-only-p string)
       (handler-case (and (quri:uri-scheme (quri:uri string)) t)
         (error () nil))))

(defun %check-iri (string)
  (handler-case (and (quri:uri-scheme (quri:uri string)) t)
    (error () nil)))

(defun %check-uri-reference-ascii (string)
  (and (%ascii-only-p string) (%check-uri-reference string)))

;;; JSON Pointer --------------------------------------------------------------------

(defun %check-json-pointer (string)
  (%parses-p (json-patch:parse-pointer string)))

(defun %check-relative-json-pointer (string)
  ;; non-negative-integer [ "#" / json-pointer ]   (draft-handrews-relative-json-pointer-01)
  (let ((end (or (position-if-not (lambda (c) (char<= #\0 c #\9)) string)
                 (length string))))
    (and (plusp end)
         (or (= end 1) (char/= (char string 0) #\0))
         (let ((rest (subseq string end)))
           (or (string= rest "#")
               (string= rest "")
               (and (char= (char rest 0) #\/) (%check-json-pointer rest)))))))

;;; regex / uuid ------------------------------------------------------------------------

(defun %check-regex (string)
  ;; a General_Category name is known without Unicode data; the matches are not asked for
  (let* ((resolver (or *regex-property-resolver* cl-ppcre:*property-resolver*))
         (*regex-property-resolver*
           (lambda (name)
             (if (%property-categories name)
                 (constantly nil)
                 (and resolver (funcall resolver name))))))
    (%parses-p (compile-ecma-regex string) json-schema-regex-error)))

(defvar *uuid-scanner* nil)

(defun %check-uuid (string)
  ;; RFC 9562 string form: 8-4-4-4-12 hex digits
  (let ((scanner (or *uuid-scanner*
                     (setf *uuid-scanner*
                           (compile-ecma-regex
                            "^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$")))))
    (regex-match-p scanner string)))

(defun install-format-checkers ()
  "Register the built-in checkers in *FORMAT-CHECKERS*."
  (loop for (name fn) in '(("date-time" %check-date-time)
                           ("date" %check-date)
                           ("time" %check-time)
                           ("duration" %check-duration)
                           ("ipv4" %check-ipv4)
                           ("ipv6" %check-ipv6)
                           ("hostname" %check-hostname)
                           ("idn-hostname" %check-idn-hostname)
                           ("email" %check-email)
                           ("idn-email" %check-idn-email)
                           ("uri" %check-uri)
                           ("uri-reference" %check-uri-reference-ascii)
                           ("iri" %check-iri)
                           ("iri-reference" %check-uri-reference)
                           ("json-pointer" %check-json-pointer)
                           ("relative-json-pointer" %check-relative-json-pointer)
                           ("regex" %check-regex)
                           ("uuid" %check-uuid))
        do (register-format-checker name (symbol-function fn))))

(install-format-checkers)
