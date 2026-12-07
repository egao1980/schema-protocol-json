(in-package #:schema-protocol-json)

;;; URI handling goes through quri (RFC 3986 parse + merge).

(defun uri-resolve (base ref)
  "Resolve REF against BASE. Both strings; result is a string."
  (cond
    ((or (null ref) (string= ref "")) (or base ""))
    ((or (null base) (string= base "")) ref)
    (t (quri:render-uri (quri:merge-uris (quri:uri ref) (quri:uri base))))))

(defun uri-split (uri)
  "\"base#frag\" → (values base fragment-or-nil). Fragment stays percent-encoded."
  (let ((pos (position #\# uri)))
    (if pos
        (values (subseq uri 0 pos) (subseq uri (1+ pos)))
        (values uri nil))))

(defun uri-base (uri)
  (values (uri-split uri)))

(defun uri-absolute-p (uri)
  (let ((colon (position #\: uri)))
    (and colon (plusp colon)
         (alpha-char-p (char uri 0))
         (loop for i from 0 below colon
               for c = (char uri i)
               always (or (alphanumericp c) (find c "+.-"))))))

(defun fragment-decode (fragment)
  "Percent-decode a URI fragment as UTF-8 (quri)."
  (if (find #\% fragment)
      (handler-case (quri:url-decode fragment :lenient t)
        (error () fragment))
      fragment))

(defun pointer-fragment-p (fragment)
  (or (string= fragment "")
      (char= (char fragment 0) #\/)))

(defun normalize-schema-uri (uri)
  "Meta-schema / $schema identity: drop an empty fragment."
  (multiple-value-bind (base frag) (uri-split uri)
    (if (or (null frag) (string= frag "")) base uri)))
