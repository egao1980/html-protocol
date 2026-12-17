(in-package #:html-backend-plump)

(defclass plump-backend (html-backend) ())

(defun make-plump-backend ()
  (make-instance 'plump-backend))

(defun use-plump-backend ()
  (setf *html-backend* (make-plump-backend)))

(defun %source-string (source)
  (etypecase source
    (string source)
    (pathname (uiop:read-file-string source))
    (stream (with-output-to-string (out)
              (loop with buf = (make-string 4096)
                    for n = (read-sequence buf source)
                    do (write-string buf out :end n)
                    until (< n (length buf)))))))

;;; Attribute order.
;;;
;;; Plump keeps an element's attributes in an EQUALP hash table, and the
;;; iteration order of a hash table is unspecified (SBCL happens to iterate
;;; in insertion order; ECL does not).  The protocol promises source order,
;;; so while BACKEND-PARSE runs we bind plump's dispatcher list
;;; (PLUMP:*TAG-DISPATCHERS*) to copies whose parsers note the lexer index
;;; right after the tag name.  For each element they return, the attributes
;;; are read again from that index with plump's own READ-ATTRIBUTE, under a
;;; local binding of PLUMP-LEXER:*INDEX*, so they are tokenised the same way
;;; plump tokenised them.  The scan sees every occurrence of a repeated name,
;;; so the first one's value is kept (WHATWG), where plump's table holds the
;;; last.  Nothing global in plump is changed; the binding ends with the
;;; parse.
;;;
;;; The same wrapped parsers also fix three things plump 2.0.0 gets wrong:
;;;   - nesting deeper than *MAX-NESTING-DEPTH* signals HTML-PARSE-ERROR
;;;     (plump recurses per level and exhausts the stack);
;;;   - an end tag with no open element is dropped (plump turns it into text
;;;     and loses its slash);
;;;   - a "/" right after a tag name is read as whitespace, as WHATWG does
;;;     (plump reads <img/src=x> as the tag name "img/src", fails, and turns
;;;     it into text without its first letter).  The parse runs on a fresh
;;;     copy of the source, so the "/" is replaced by a space in that copy
;;;     and the tag is read again.

(defvar *attribute-order* nil
  "While BACKEND-PARSE runs: an EQ hash table that maps each plump element to
its attributes as (name . value) pairs in source order, repeats included.")

(defparameter *tag-whitespace*
  '(#\Space #\Newline #\Tab #\Return #\Linefeed #\Page)
  "The whitespace set of plump's READ-ATTRIBUTES loop.")

(defun %scan-attributes (start)
  "Attributes, as (name . value) pairs, of the start tag whose name ends at
lexer index START, in source order, repeats included.  Mirrors plump's
READ-ATTRIBUTES loop, without moving the lexer."
  (let ((plump-lexer:*index* start))
    (loop for char = (plump-lexer:peek)
          until (member char '(#\/ #\> nil))
          if (member char *tag-whitespace*)
            do (plump-lexer:advance)
          else
            collect (plump-parser:read-attribute))))

(defvar *depth* 0
  "While BACKEND-PARSE runs: how many tag parsers are running, i.e. the
nesting depth of the tag being read.")

(defun %no-node ()
  "Returned to plump's READ-TAG in place of a node when nothing was made: a
dropped end tag, or a tag rewound to be read again.  A node outside the
document (an empty text node under a root of its own): READ-TAG wants a node,
and any non-NIL value keeps plump from turning the tag into text."
  (plump:make-text-node (plump:make-root) ""))

(defun %slash-in-tag-name (name)
  "Position of a \"/\" inside NAME when NAME is a start tag's name (not an end
tag, comment, doctype, CDATA or processing instruction), else NIL."
  (and (plusp (length name))
       (not (find (char name 0) "/!?"))
       (position #\/ name :start 1)))

(defun %end-tag-name-p (name)
  (and (plusp (length name)) (char= #\/ (char name 0))))

(defun %ordering-dispatcher (dispatcher)
  ;; COPY-TAG-DISPATCHER and TAG-DISPATCHER-PARSER are the accessors of
  ;; plump's TAG-DISPATCHER struct.  Plump does not export them, but its
  ;; exported DEFINE-TAG-PARSER macro expands into them.
  (let ((copy (plump-parser::copy-tag-dispatcher dispatcher))
        (parse (plump-parser::tag-dispatcher-parser dispatcher)))
    (setf (plump-parser::tag-dispatcher-parser copy)
          (lambda (name)
            (let ((start plump-lexer:*index*)
                  (slash (%slash-in-tag-name name)))
              (cond
                (slash
                 ;; <img/src=x>: replace the "/" with a space (in our copy
                 ;; of the source) and rewind to the "<" to read it again.
                 (let ((name-start (- start (length name))))
                   (setf (char plump-lexer:*string* (+ name-start slash)) #\Space
                         plump-lexer:*index* (1- name-start))
                   (%no-node)))
                (t
                 (let ((*depth* (1+ *depth*)))
                   (when (> *depth* *max-nesting-depth*)
                     ;; THROW, not ERROR: plump prints a line for every error that passes
                     ;; through its lexer.  BACKEND-PARSE catches it and signals.
                     (throw '%too-deep *depth*))
                   (let ((node (funcall parse name)))
                     (when (plump:element-p node)
                       (setf (gethash node *attribute-order*)
                             (%scan-attributes start)))
                     (cond (node node)
                           ;; An end tag with no open element: drop it.
                           ((%end-tag-name-p name) (%no-node))
                           (t nil)))))))))
    copy))

(defun %parse-ordered (string)
  "PLUMP:PARSE STRING, recording each element's attribute order in
*ATTRIBUTE-ORDER*."
  (let ((plump:*tag-dispatchers*
          (mapcar #'%ordering-dispatcher plump:*tag-dispatchers*)))
    (plump:parse string)))

(defun %attr-value (v)
  (cond ((stringp v) v)
        ((null v) "")
        (t (princ-to-string v))))

(defun %attr-alist (element)
  "ELEMENT's attributes as a fresh alist, in source order.  A name repeated in
the source keeps its first position and its first value.  A name that
VALID-HTML-NAME-P refuses (a quote or \"<\" in it, or empty) is dropped: it
could not be serialized."
  (let* ((table (plump:attributes element))
         (out nil))
    (flet ((emit (name value)
             (let ((key (canonical-attribute-name name)))
               (when (and (valid-html-name-p key)
                          (not (assoc key out :test #'string=)))
                 (push (cons key (%attr-value value)) out)))))
      (dolist (pair (and *attribute-order* (gethash element *attribute-order*)))
        (when (nth-value 1 (gethash (car pair) table))
          (emit (car pair) (cdr pair))))
      ;; Anything the scan did not see (an element built outside the parser):
      ;; append it sorted by name, so the result never depends on hash order.
      (let ((rest nil))
        (maphash (lambda (k v)
                   (unless (assoc (canonical-attribute-name k) out :test #'string=)
                     (push (cons k v) rest)))
                 table)
        (dolist (pair (sort rest #'string< :key (lambda (p) (string-downcase (car p)))))
          (emit (car pair) (cdr pair)))))
    (nreverse out)))

(defun %from-plump (node)
  (cond
    ((plump:root-p node)
     (make-html-document
      :children (loop for child across (plump:children node)
                      for converted = (%from-plump child)
                      when converted collect converted)))
    ((plump:doctype-p node)
     (make-instance 'html-doctype :name (or (plump:doctype node) "html")))
    ((plump:comment-p node)
     (make-instance 'html-comment :data (plump:text node)))
    ((plump:textual-node-p node)
     ;; Plump gives an empty raw-text element (<script src=..></script>) one
     ;; empty text child. An empty text node carries nothing: drop it, so
     ;; the tree matches what html-protocol builds.
     (let ((text (plump:text node)))
       (when (plusp (length text))
         (make-instance 'html-text :data text))))
    ((plump:element-p node)
     (make-html-element (plump:tag-name node)
                        :attributes (%attr-alist node)
                        :children (loop for child across (plump:children node)
                                        for converted = (%from-plump child)
                                        when converted collect converted)))
    (t nil)))

(defmethod backend-parse ((backend plump-backend) source &key)
  (handler-case
      (let* ((*attribute-order* (make-hash-table :test 'eq))
             (*depth* 0)
             (root (catch '%too-deep
                     ;; A fresh simple string: the parse may rewrite a "/" in it.
                     (%parse-ordered (copy-seq (%source-string source))))))
        (when (integerp root)
          (error 'html-parse-error
                 :message (format nil "elements nested deeper than ~D (*max-nesting-depth*)"
                                  *max-nesting-depth*)))
        (%from-plump root))
    (html-parse-error (e)
      (error e))
    (error (e)
      (error 'html-parse-error :message (princ-to-string e)))
    (storage-condition (e)
      (error 'html-parse-error :message (princ-to-string e)))))

(use-plump-backend)
