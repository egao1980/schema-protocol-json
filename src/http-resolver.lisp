(in-package #:schema-protocol-json)

;;; Remote $ref over HTTP(S) through http-protocol (system schema-protocol-json/http).
;;; Off unless the caller passes the resolver: COMPILE-VALIDATOR never
;;; fetches by default. The caller's *HTTP-BACKEND* does the request.

(defclass http-resolver (schema-resolver)
  ((allowed-hosts :initarg :allowed-hosts :initform nil :reader http-resolver-allowed-hosts
                  :documentation "NIL = any host; else a list of host names.")
   (max-bytes :initarg :max-bytes :initform (* 4 1024 1024) :reader http-resolver-max-bytes)
   (cache :initform (make-hash-table :test #'equal) :reader http-resolver-cache)
   (fallback :initarg :fallback :initform nil :reader http-resolver-fallback
             :documentation "Resolver tried for non-HTTP URIs and refused hosts."))
  (:documentation "Fetches http:// and https:// schema documents with http-protocol."))

(defun make-http-resolver (&key allowed-hosts (max-bytes (* 4 1024 1024)) fallback)
  (make-instance 'http-resolver :allowed-hosts allowed-hosts :max-bytes max-bytes
                                :fallback fallback))

(defun %http-uri-allowed-p (resolver uri)
  (let ((parsed (ignore-errors (quri:uri uri))))
    (and parsed
         (member (quri:uri-scheme parsed) '("http" "https") :test #'equalp)
         (or (null (http-resolver-allowed-hosts resolver))
             (member (quri:uri-host parsed) (http-resolver-allowed-hosts resolver)
                     :test #'equalp)))))

(defmethod resolve-schema-uri ((resolver http-resolver) uri)
  (cond
    ((not (%http-uri-allowed-p resolver uri))
     (resolve-schema-uri (http-resolver-fallback resolver) uri))
    (t
     (multiple-value-bind (doc found) (gethash uri (http-resolver-cache resolver))
       (if found
           doc
           (let* ((response (http:get uri))
                  (status (http-protocol:response-status response))
                  (body (http-protocol:response-body response)))
             (unless (<= 200 status 299)
               (error 'json-schema-ref-error :ref uri
                                             :message (format nil "HTTP status ~D" status)))
             (when (and (or (stringp body) (typep body '(vector (unsigned-byte 8))))
                        (> (length body) (http-resolver-max-bytes resolver)))
               (error 'json-schema-limit-error :limit :max-bytes
                                               :value (http-resolver-max-bytes resolver)
                                               :message uri))
             (setf (gethash uri (http-resolver-cache resolver))
                   (json-protocol:decode body))))))))
