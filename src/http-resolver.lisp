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
                            :documentation "With no allow-list: also fetch from IP literals that are not
                             global addresses, and from numeric hosts that are not
                             canonical IPv4 literals (see %PRIVATE-ADDRESS-P).")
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

(defparameter +refused-networks+
  (mapcar #'ip-protocol:parse-network
          '("0.0.0.0/8" "100.64.0.0/10" "192.0.0.0/24" "198.18.0.0/15" "240.0.0.0/4"
            "::/96" "100::/64" "2001::/32" "64:ff9b:1::/48" "fec0::/10"))
  "Special-purpose ranges refused on top of ip-protocol's loopback, private,
   link-local, unspecified and multicast predicates: this network, shared
   (CGNAT), IETF protocol, benchmarking, reserved and broadcast; IPv4-compatible,
   discard, Teredo, local-use NAT64 and site-local IPv6. To be replaced by
   ip-protocol's IP-GLOBAL-P (egao1980/ip-protocol#9).")

(defun %parse-address (string)
  "STRING as a normalized IP-ADDRESS (IPv4-mapped unmapped), or NIL."
  (handler-case (ip-protocol:normalize-ip (ip-protocol:parse-ip string))
    (ip-protocol:ip-error () nil)))

(defun %embedded-ipv4 (ip)
  "The IPv4 address inside a NAT64 (64:ff9b::/96) or 6to4 (2002::/16) IP, or NIL."
  (flet ((v4 (n)
           (%parse-address (format nil "~D.~D.~D.~D" (ldb (byte 8 24) n) (ldb (byte 8 16) n)
                                   (ldb (byte 8 8) n) (ldb (byte 8 0) n)))))
    (when (ip-protocol:ipv6-address-p ip)
      (let ((n (ip-protocol:ip-integer ip)))
        (cond ((= (ash n -32) #x0064ff9b0000000000000000) (v4 (ldb (byte 32 0) n)))
              ((= (ash n -112) #x2002) (v4 (ldb (byte 32 80) n))))))))

(defun %non-global-address-p (ip)
  (or (ip-protocol:ip-loopback-p ip) (ip-protocol:ip-private-p ip)
      (ip-protocol:ip-link-local-p ip) (ip-protocol:ip-unspecified-p ip)
      (ip-protocol:ip-multicast-p ip)
      (some (lambda (net) (ip-protocol:ip-contains-p net ip)) +refused-networks+)
      (let ((v4 (%embedded-ipv4 ip)))
        (and v4 (%non-global-address-p v4)))))

(defun %ends-in-number-p (host)
  "The last label of HOST (one trailing dot dropped) is a number: decimal
   digits or 0x hex, as resolvers (inet_aton) and the WHATWG URL parser read it."
  (let* ((end (if (and (> (length host) 1) (char= (char host (1- (length host))) #\.))
                  (1- (length host))
                  (length host)))
         (start (let ((dot (position #\. host :end end :from-end t)))
                  (if dot (1+ dot) 0)))
         (label (subseq host start end)))
    (and (plusp (length label))
         (or (every #'digit-char-p label)
             (and (>= (length label) 2)
                  (string-equal "0x" label :end2 2)
                  (every (lambda (c) (digit-char-p c 16)) (subseq label 2)))))))

(defun %private-address-p (host)
  "HOST is refused unless private addresses are allowed: an IP literal that
   is not a global address (loopback, private, link-local, unspecified,
   multicast, a special-purpose range, or NAT64 / 6to4 around such an IPv4
   address); a scoped IPv6 literal (zone id); a bracketed host that does not
   parse; a host ending in a number that is not a canonical IPv4 literal
   (127.1, 2130706433, 0x7f.0.0.1, 0177.0.0.1, which resolvers read as
   addresses)."
  (cond
    ((and (plusp (length host)) (char= (char host 0) #\[))
     (let ((bare (string-trim "[]" host)))
       (or (find #\% bare)
           (let ((ip (%parse-address bare)))
             (or (null ip) (%non-global-address-p ip))))))
    ((%ends-in-number-p host)
     (let ((ip (%parse-address host)))
       (or (null ip)
           (not (ip-protocol:ipv4-address-p ip))
           (%non-global-address-p ip))))
    (t nil)))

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
