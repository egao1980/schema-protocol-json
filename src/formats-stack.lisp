(in-package #:schema-protocol-json)

;;; Built-in "format" checkers (system schema-protocol-json/formats).
;;; Each format goes through the stack library that owns the syntax:
;;;   date-time date time      datetime-protocol
;;;   ipv4 ipv6                ip-protocol
;;;   hostname idn-hostname    cl-stack-idna (UTS #46 / IDNA2008)
;;;   email idn-email          mail-protocol (RFC 5322 addr-spec)
;;;   uri uri-reference iri*   quri
;;;   json-pointer, relative-json-pointer   json-patch
;;;   regex                    this package's ECMA-262 translation
;;; No checker yet (annotation only): duration, uri-template.
;;; Gaps in the owning libraries are tracked as issues there (see README).

(defmacro %parses-p (form &rest conditions)
  "T when FORM returns without signalling one of CONDITIONS (default ERROR)."
  `(handler-case (progn ,form t)
     (,(if conditions `(or ,@conditions) 'error) () nil)))

(defun %ascii-only-p (string)
  (every (lambda (c) (< (char-code c) 128)) string))

;;; date / time ---------------------------------------------------------------

(defun %check-date-time (string)
  (and (not (find #\[ string))
       (%parses-p (datetime-protocol:parse-rfc3339 string))))

(defun %check-date (string)
  (%parses-p (datetime-protocol:parse-iso-date string)))

(defun %check-time (string)
  ;; RFC 3339 full-time = partial-time time-offset: parse it as the time
  ;; part of a date-time on a fixed date.
  (and (not (find #\[ string))
       (%parses-p (datetime-protocol:parse-rfc3339
                   (concatenate 'string "1970-01-01T" string)))))

;;; network ---------------------------------------------------------------------

(defun %check-ipv4 (string)
  (handler-case (ip-protocol:ipv4-address-p (ip-protocol:parse-ip string))
    (error () nil)))

(defun %check-ipv6 (string)
  (handler-case (ip-protocol:ipv6-address-p (ip-protocol:parse-ip string))
    (error () nil)))

(defun %check-idn-hostname (string)
  (and (plusp (length string))
       (%parses-p (cl-stack-idna:to-ascii string))))

(defun %check-hostname (string)
  (and (%ascii-only-p string)
       (%check-idn-hostname string)))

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
  (%parses-p (compile-ecma-regex string) json-schema-regex-error))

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
