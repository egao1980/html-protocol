(in-package #:html-protocol)

(define-condition html-error (error)
  ((message :initarg :message :reader html-error-message :initform nil))
  (:report (lambda (c s)
             (format s "HTML error~@[: ~A~]" (html-error-message c)))))

(define-condition html-parse-error (html-error) ())
(define-condition html-encode-error (html-error) ())

(define-condition html-parse-issue (condition)
  ((code :initarg :code :reader html-parse-issue-code)
   (position :initarg :position :initform nil :reader html-parse-issue-position))
  (:report (lambda (c s)
             (format s "HTML parse error ~(~A~)~@[ at ~D~]"
                     (html-parse-issue-code c) (html-parse-issue-position c))))
  (:documentation "A WHATWG parse error a browser recovers from: SIGNALled,
not an error, so decoding goes on when nothing handles it. CODE is the
spec's error code as a keyword (:missing-semicolon-after-character-reference),
POSITION the index in the input where the construct starts."))

(defclass html-backend () ()
  (:documentation "Base class for html-protocol backends."))
