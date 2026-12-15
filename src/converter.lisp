(defpackage #:almighty-html/converter
  (:use #:cl)
  (:export #:convert-html-to-almighty))

(in-package #:almighty-html/converter)

(defun convert-html-to-almighty (source &optional output-path (indent 2))
  "Convert HTML to almighty-html s-expression format.
SOURCE is either a pathname/filename string to an HTML file or an
almighty-html/parser:document-node.
When OUTPUT-PATH is provided, writes the result to OUTPUT-PATH and returns it.
When OUTPUT-PATH is NIL, returns the lispified string directly.
INDENT controls indentation (default 2 spaces per level, NIL for compact output)."
  (let ((doc (etypecase source
               ((or string pathname)
                (almighty-html/parser:parse-html
                 (uiop:read-file-string source :external-format :utf-8)))
               (almighty-html/parser:document-node source))))
    (if output-path
        (almighty-html/parser/serializer:write-lispified-node doc output-path :indent indent)
        (almighty-html/parser/serializer:lispify-node doc :indent indent))))
