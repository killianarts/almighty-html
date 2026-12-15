;;;; serializer.lisp — DOM-to-HTML and DOM-to-Lisp serializer
;;;; Converts a DOM tree back into an HTML string or almighty-html s-expression.

(defpackage #:almighty-html/parser/serializer
  (:use #:cl)
  (:local-nicknames (#:dom #:almighty-html/parser/dom))
  (:import-from #:almighty-html/utils
                #:write-escaped-html-text
                #:write-escaped-html-attribute)
  (:export #:serialize-node
           #:lispify-node
           #:write-lispified-node))

(in-package #:almighty-html/parser/serializer)

(defparameter *void-elements-table*
  (let ((ht (make-hash-table :test #'equalp)))
    (dolist (name dom:*void-elements* ht)
      (setf (gethash name ht) t))))

(defparameter *raw-text-elements-table*
  (let ((ht (make-hash-table :test #'equalp)))
    (dolist (name dom:*raw-text-elements* ht)
      (setf (gethash name ht) t))))

(defun serialize-node (node &key (indent nil) (level 0))
  "Serialize a DOM node to an HTML string.
If INDENT is non-NIL, pretty-print with that many spaces per level."
  (with-output-to-string (s)
    (serialize-to-stream node s indent level)))

(defun serialize-to-stream (node stream indent level)
  (typecase node
    (dom:document-node
     (loop for child across (dom:node-children node)
           do (serialize-to-stream child stream indent level)))

    (dom:doctype-node
     (when indent (write-indent stream indent level))
     (write-string "<!DOCTYPE " stream)
     (write-string (or (dom:doctype-name node) "html") stream)
     (write-char #\> stream)
     (when indent (write-char #\Newline stream)))

    (dom:text-node
     (let ((data (dom:text-data node)))
       (if indent
           (let ((trimmed (string-trim '(#\Space #\Tab #\Newline) data)))
             (when (> (length trimmed) 0)
               (write-indent stream indent level)
               (write-escaped-html-text trimmed stream :escape-quotes nil)
               (write-char #\Newline stream)))
           (write-escaped-html-text data stream :escape-quotes nil))))

    (dom:comment-node
     (when indent (write-indent stream indent level))
     (write-string "<!--" stream)
     (write-string (dom:comment-data node) stream)
     (write-string "-->" stream)
     (when indent (write-char #\Newline stream)))

    (dom:element-node
     (let ((tag (dom:element-tag-name node)))
       (when indent (write-indent stream indent level))
       (write-char #\< stream)
       (write-string tag stream)
       ;; Attributes
       (loop for (name . value) in (dom:element-attributes node)
             do (write-char #\Space stream)
                (write-string name stream)
                (write-string "=\"" stream)
                (write-escaped-html-attribute value stream :collapse-whitespace nil)
                (write-char #\" stream))
       ;; Void vs normal element
       (cond
         ((gethash tag *void-elements-table*)
          (write-char #\> stream)
          (when indent (write-char #\Newline stream)))
         (t
          (write-char #\> stream)
          (when indent (write-char #\Newline stream))
          ;; Children — raw text elements get unescaped output
          (if (gethash tag *raw-text-elements-table*)
              (loop for child across (dom:node-children node)
                    when (typep child 'dom:text-node)
                      do (write-string (dom:text-data child) stream))
              (loop for child across (dom:node-children node)
                    do (serialize-to-stream child stream indent (1+ level))))
          ;; Closing tag
          (when indent (write-indent stream indent level))
          (write-string "</" stream)
          (write-string tag stream)
          (write-char #\> stream)
          (when indent (write-char #\Newline stream))))))))

(defun lispify-node (node &key (indent 2) (level 0))
  "Serialize a DOM node to a Lisp s-expression string.
INDENT controls indentation (default 2 spaces per level, NIL for compact output)."
  (with-output-to-string (s)
    (serialize-to-lisp node s indent level)))

(defun write-escaped-lisp-string (string stream)
  "Write STRING to STREAM escaped for inclusion in a Lisp double-quoted string literal."
  (loop for ch across string
        do (case ch
             (#\\ (write-string "\\\\" stream))
             (#\" (write-string "\\\"" stream))
             (t   (write-char ch stream)))))

(defun lisp-visible-p (node indent)
  "Return T if NODE would produce output in lispified form."
  (typecase node
    (dom:doctype-node nil)
    (dom:comment-node nil)
    (dom:text-node
     (if indent
         (let ((trimmed (string-trim '(#\Space #\Tab #\Newline) (dom:text-data node))))
           (> (length trimmed) 0))
         t))
    (t t)))

(defun serialize-to-lisp (node stream indent level)
  "Serialize NODE to STREAM as an almighty-html s-expression without a trailing newline."
  (typecase node
    (dom:document-node
     (let ((visible (remove-if-not (lambda (c) (lisp-visible-p c indent))
                                   (coerce (dom:node-children node) 'list))))
       (loop for (child . rest) on visible
             do (serialize-to-lisp child stream indent level)
                (when rest
                  (write-char (if indent #\Newline #\Space) stream)))))

    (dom:doctype-node nil)

    (dom:text-node
     (let ((data (dom:text-data node)))
       (if indent
           ;; Preserve spaces around inline elements (e.g. <i>/<b> within <p>)
           (let ((trimmed (string-trim '(#\Tab #\Newline) data)))
             (when (> (length trimmed) 0)
               (write-indent stream indent level)
               (write-char #\" stream)
               (write-escaped-lisp-string trimmed stream)
               (write-char #\" stream)))
           (progn
             (write-char #\" stream)
             (write-escaped-lisp-string data stream)
             (write-char #\" stream)))))

    (dom:comment-node nil)

    (dom:element-node
     (let ((tag (dom:element-tag-name node)))
       (when indent (write-indent stream indent level))
       (write-char #\( stream)
       (write-string tag stream)
       ;; Attributes
       (loop for (name . value) in (dom:element-attributes node)
             do (write-string " :" stream)
                (write-string name stream)
                (write-string " \"" stream)
                (write-escaped-lisp-string value stream)
                (write-char #\" stream))
       ;; Void vs normal element
       (cond
         ((gethash tag *void-elements-table*)
          (write-char #\) stream))
         (t
          (let ((visible (remove-if-not (lambda (c) (lisp-visible-p c indent))
                                        (coerce (dom:node-children node) 'list))))
            (cond
              ((null visible)
               (write-char #\) stream))
              ((null indent)
               (dolist (child visible)
                 (write-char #\Space stream)
                 (serialize-to-lisp child stream nil level))
               (write-char #\) stream))
              ((and (null (rest visible))
                    (typep (first visible) 'dom:text-node))
               ;; Single text child stays inline on the same line
               (let ((trimmed (string-trim '(#\Tab #\Newline) (dom:text-data (first visible)))))
                 (write-string " \"" stream)
                 (write-escaped-lisp-string trimmed stream)
                 (write-string "\")" stream)))
              (t
               (write-char #\Newline stream)
               (loop for (child . rest) on visible
                     do (serialize-to-lisp child stream indent (1+ level))
                        (when rest (write-char #\Newline stream)))
               (write-char #\) stream))))))))))

(defun write-lispified-node (node-or-string path &key (indent 2) (if-exists :supersede))
  "Write the lispified representation of a DOM node to a file at PATH.
NODE-OR-STRING can be a DOM node (which will be lispified) or a string
already produced by LISPIFY-NODE.
INDENT controls indentation (default 2 spaces per level, NIL for no indentation).
IF-EXISTS is passed to OPEN (default :supersede)."
  (with-open-file (stream path :direction :output
                               :if-exists if-exists
                               :if-does-not-exist :create
                               :external-format :utf-8)
    (if (stringp node-or-string)
        (write-string node-or-string stream)
        (serialize-to-lisp node-or-string stream indent 0)))
  path)

(defun write-indent (stream indent level)
  (loop repeat (* indent level) do (write-char #\Space stream)))
