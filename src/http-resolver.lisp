(in-package #:schema-protocol-json)

;;; Remote $ref over HTTP(S) through http-protocol (system schema-protocol-json/http).
;;; Off unless the caller passes the resolver: COMPILE-VALIDATOR never
;;; fetches by default. The caller's *HTTP-BACKEND* does the request.

(defclass http-resolver (schema-resolver)
  ((allowed-hosts :initarg :allowed-hosts :initform nil :reader http-resolver-allowed-hosts
                  :documentation "NIL = any host but private address literals; else a
                   list of host names. Checked on every redirect hop.")
   (allow-private-addresses :initarg :allow-private-addresses :initform nil
                            :reader http-resolver-allow-private-addresses
                            :documentation "With no allow-list: also fetch from loopback,
                             private, link-local and unspecified IP literals.")
   (max-bytes :initarg :max-bytes :initform (* 4 1024 1024) :reader http-resolver-max-bytes
              :documentation "Body size cap, enforced while the body is read.")
   (max-redirects :initarg :max-redirects :initform 5 :reader http-resolver-max-redirects)
   (timeout :initarg :timeout :initform 30 :reader http-resolver-timeout
            :documentation "http-protocol :TIMEOUT per request (seconds, plist or HTTP-TIMEOUT).")
   (cache :initform (make-hash-table :test #'equal) :reader http-resolver-cache)
   (fallback :initarg :fallback :initform nil :reader http-resolver-fallback
             :documentation "Resolver tried for non-HTTP URIs and refused hosts."))
  (:documentation "Fetches http:// and https:// schema documents with http-protocol.
   Redirects are followed here, with the host check on each hop. Host names
   are not resolved: a public name that points at a private address is
   only kept out by ALLOWED-HOSTS."))

(defun make-http-resolver (&key allowed-hosts allow-private-addresses (max-bytes (* 4 1024 1024))
                             (max-redirects 5) (timeout 30) fallback)
  (make-instance 'http-resolver :allowed-hosts allowed-hosts
                                :allow-private-addresses allow-private-addresses
                                :max-bytes max-bytes :max-redirects max-redirects
                                :timeout timeout :fallback fallback))

(defun %private-address-p (host)
  "HOST is an IP literal (IPv6 in brackets or not) for loopback, private,
   link-local or unspecified addresses."
  (let* ((bare (string-trim "[]" host))
         (ip (ignore-errors (ip-protocol:normalize-ip (ip-protocol:parse-ip bare)))))
    (and ip
         (or (ip-protocol:ip-loopback-p ip) (ip-protocol:ip-private-p ip)
             (ip-protocol:ip-link-local-p ip) (ip-protocol:ip-unspecified-p ip)))))

(defun %http-uri-allowed-p (resolver uri)
  (let* ((parsed (ignore-errors (quri:uri uri)))
         (host (and parsed (quri:uri-host parsed)))
         (allowed (http-resolver-allowed-hosts resolver)))
    (and host
         (member (quri:uri-scheme parsed) '("http" "https") :test #'equalp)
         (if allowed
             (member host allowed :test #'equalp)
             (or (http-resolver-allow-private-addresses resolver)
                 (not (%private-address-p host)))))))

(defun %read-capped (body max uri)
  "BODY (stream, octets or string) as octets or a string, at most MAX octets."
  (flet ((too-big ()
           (error 'json-schema-limit-error :limit :max-bytes :value max :message uri)))
    (cond
      ((streamp body)
       (unwind-protect
            (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
                  (buf (make-array 8192 :element-type '(unsigned-byte 8))))
              (loop for n = (read-sequence buf body)
                    while (plusp n)
                    do (when (> (+ (length out) n) max) (too-big))
                       (loop for i below n do (vector-push-extend (aref buf i) out)))
              (coerce out '(simple-array (unsigned-byte 8) (*))))
         (close body)))
      ((and (or (stringp body) (typep body '(vector (unsigned-byte 8))))
            (> (length body) max))
       (too-big))
      (t body))))

(defun %http-fetch (resolver uri)
  "GET URI, following redirects here so each hop passes the host check."
  (loop with url = uri
        for hops from 0
        do (let* ((response (http:get url :max-redirects 0 :want-stream t
                                          :timeout (http-resolver-timeout resolver)))
                  (status (http-protocol:response-status response))
                  (body (http-protocol:response-body response)))
             (cond
               ((<= 300 status 399)
                (when (streamp body) (close body))
                (let ((location (http-protocol:response-header response "location")))
                  (unless location
                    (error 'json-schema-ref-error :ref uri
                                                  :message (format nil "HTTP ~D without Location" status)))
                  (when (>= hops (http-resolver-max-redirects resolver))
                    (error 'json-schema-ref-error :ref uri :message "too many redirects"))
                  (setf url (quri:render-uri (quri:merge-uris (quri:uri location) (quri:uri url))))
                  (unless (%http-uri-allowed-p resolver url)
                    (error 'json-schema-ref-error
                           :ref uri
                           :message (format nil "redirect to a refused host: ~A" url)))))
               ((<= 200 status 299)
                (return (%read-capped body (http-resolver-max-bytes resolver) uri)))
               (t
                (when (streamp body) (close body))
                (error 'json-schema-ref-error :ref uri
                                              :message (format nil "HTTP status ~D" status)))))))

(defmethod resolve-schema-uri ((resolver http-resolver) uri)
  (cond
    ((not (%http-uri-allowed-p resolver uri))
     (resolve-schema-uri (http-resolver-fallback resolver) uri))
    (t
     (multiple-value-bind (doc found) (gethash uri (http-resolver-cache resolver))
       (if found
           doc
           (setf (gethash uri (http-resolver-cache resolver))
                 (json-protocol:decode (%http-fetch resolver uri))))))))
