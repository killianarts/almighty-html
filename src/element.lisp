(defpackage #:almighty-html/element
  (:use #:cl)
  (:import-from #:almighty-html/utils
                #:*collapse-attribute-whitespace*
                #:write-escaped-html-text
                #:write-escaped-html-attribute)
  (:import-from #:almighty-html/parser/dom
                #:*void-elements*)
  (:export #:element
           #:tag
           #:html-tag
           #:self-closing-tag
           #:fragment
           #:raw-fragment
           #:comment-element
           #:component
           #:create-element
           #:element-type
           #:element-props
           #:element-children
           #:expand-component
           #:void-tag-p
           #:symbol-html-name
           #:render-to-stream
           #:render-to-string
           #:render-almighty-object))
(in-package #:almighty-html/element)

;;; Tag name & void element caches

(defparameter *void-tag-table*
  (let ((ht (make-hash-table :test #'eq)))
    (dolist (name *void-elements* ht)
      (setf (gethash (intern (string-upcase name) :keyword) ht) t)))
  "Hash table of HTML void tag keywords derived from ALMIGHTY-HTML/PARSER/DOM:*VOID-ELEMENTS*.")

(defun void-tag-p (keyword)
  "Return T if KEYWORD names an HTML void (self-closing) element."
  (and (gethash keyword *void-tag-table*) t))

(defparameter *html-name-cache*
  (make-hash-table :test #'eq #+sbcl :synchronized #+sbcl t)
  "Cache mapping tag/attribute keywords to their HTML name strings.")

(defun symbol-html-name (sym)
  "Return the HTML tag or attribute name string for SYM, caching the result.
All-uppercase symbol names are downcased; mixed-case (pipe-escaped) names such as
:|viewBox| preserve their exact casing."
  (or (gethash sym *html-name-cache*)
      (let* ((raw (symbol-name sym))
             (converted (if (some #'lower-case-p raw)
                            raw
                            (string-downcase raw))))
        (setf (gethash sym *html-name-cache*) converted))))

;;; Element struct hierarchy

(defstruct (element (:constructor nil))
  type
  props
  children)

(defstruct (tag (:include element)
                (:conc-name %tag-)
                (:constructor %make-tag (type props children &optional name)))
  name)

(defstruct (html-tag (:include tag)
                     (:conc-name %html-tag-)
                     (:constructor %make-html-tag (type props children &optional name))))

(defstruct (self-closing-tag (:include tag)
                             (:conc-name %self-closing-tag-)
                             (:constructor %make-self-closing-tag (type props children &optional name))))

(defstruct (fragment (:include tag)
                     (:conc-name %fragment-)
                     (:constructor %make-fragment (type props children))))

(defstruct (raw-fragment (:include fragment)
                         (:conc-name %raw-fragment-)
                         (:constructor %make-raw-fragment (type props children))))

(defstruct (comment-element (:include element)
                            (:conc-name %comment-)
                            (:constructor %make-comment-element (type props children))))

(defstruct (component (:include element)
                      (:conc-name %component-)
                      (:constructor %make-component (type props children))))

;;; Child flattening (used for component :children and pretty-printing)

(defun flatten-children (children)
  "Flatten nested lists (and dotted pairs) of CHILDREN into a flat list, dropping NILs."
  (let ((acc nil))
    (labels ((walk (x)
               (cond
                 ((null x))
                 ((consp x)
                  (walk (car x))
                  (walk (cdr x)))
                 (t (push x acc)))))
      (walk children))
    (nreverse acc)))

;;; Factory

(defun create-element (type props children)
  "Construct an ALMIGHTY-HTML element for TYPE (a keyword or component function)."
  (cond
    ((functionp type)
     (%make-component type props (flatten-children children)))
    ((eq type :<>)
     (%make-fragment type props children))
    ((eq type :raw!)
     (%make-raw-fragment type props children))
    ((eq type :<!--)
     (%make-comment-element type props children))
    ((eq type :html)
     (%make-html-tag type props children "html"))
    ((keywordp type)
     (let ((name (symbol-html-name type)))
       (if (gethash type *void-tag-table*)
           (%make-self-closing-tag type props children name)
           (%make-tag type props children name))))
    (t
     (error "element-type must be a keyword or a function, got ~s." type))))

;;; Component expansion

(defun element-props-with-children (element)
  (let ((props (element-props element))
        (children (element-children element)))
    (if children
        (append props (list :children children))
        props)))

(defgeneric expand-component (element)
  (:documentation "Invoke a component element's function to obtain its rendered element."))

(defmethod expand-component ((element component))
  (apply (element-type element) (element-props-with-children element)))

;;; Extensible custom object rendering

(defgeneric render-almighty-object (object)
  (:documentation "Convert a custom Lisp object into an ALMIGHTY-HTML element, string, or NIL for rendering."))

(defmethod render-almighty-object (object)
  (princ-to-string object))

;;; Direct-to-stream props writer

(defun write-props (props stream)
  (when props
    (loop for (key value) on props by #'cddr
          do (cond
               ((null value))
               ((eq value t)
                (write-char #\Space stream)
                (write-string (symbol-html-name key) stream))
               ((stringp value)
                (write-char #\Space stream)
                (write-string (symbol-html-name key) stream)
                (write-string "=\"" stream)
                (write-escaped-html-attribute
                 value stream
                 :collapse-whitespace *collapse-attribute-whitespace*)
                (write-char #\" stream))
               (t
                (write-char #\Space stream)
                (write-string (symbol-html-name key) stream)
                (write-string "=\"" stream)
                (write-escaped-html-attribute
                 (princ-to-string value) stream
                 :collapse-whitespace *collapse-attribute-whitespace*)
                (write-char #\" stream))))))

;;; Direct-to-stream raw content writer

(defun write-raw-children (children stream)
  (cond
    ((null children))
    ((stringp children)
     (write-string children stream))
    ((consp children)
     (write-raw-children (car children) stream)
     (write-raw-children (cdr children) stream))
    ((typep children 'element)
     (render-compact children stream))
    (t
     (princ children stream))))

;;; Compact (fast) renderer

(defun render-compact (node stream)
  (cond
    ((null node))
    ((stringp node)
     (write-escaped-html-text node stream))
    ((consp node)
     (render-compact (car node) stream)
     (render-compact (cdr node) stream))
    ((typep node 'raw-fragment)
     (write-raw-children (element-children node) stream))
    ((typep node 'fragment)
     (render-compact (element-children node) stream))
    ((typep node 'self-closing-tag)
     (write-char #\< stream)
     (write-string (%tag-name node) stream)
     (write-props (element-props node) stream)
     (write-char #\> stream))
    ((typep node 'html-tag)
     (write-string "<!DOCTYPE html><html" stream)
     (write-props (element-props node) stream)
     (write-char #\> stream)
     (render-compact (element-children node) stream)
     (write-string "</html>" stream))
    ((typep node 'tag)
     (let ((name (%tag-name node)))
       (write-char #\< stream)
       (write-string name stream)
       (write-props (element-props node) stream)
       (write-char #\> stream)
       (render-compact (element-children node) stream)
       (write-string "</" stream)
       (write-string name stream)
       (write-char #\> stream)))
    ((typep node 'comment-element)
     (write-string "<!--" stream)
     (write-raw-children (element-children node) stream)
     (write-string "-->" stream))
    ((typep node 'component)
     (render-compact (expand-component node) stream))
    ((numberp node)
     (princ node stream))
    (t
     (let ((rendered (render-almighty-object node)))
       (cond
         ((null rendered))
         ((eq rendered node)
          (write-escaped-html-text (princ-to-string rendered) stream))
         (t
          (render-compact rendered stream)))))))

;;; Pretty renderer

(defparameter *indent-spaces* (make-string 64 :initial-element #\Space))

(defun write-indent (stream depth)
  (let ((n (* 2 depth)))
    (declare (type fixnum n))
    (loop while (> n 64)
          do (write-string *indent-spaces* stream)
             (decf n 64))
    (when (> n 0)
      (write-string *indent-spaces* stream :end n))))

(defun collect-pretty-children (children)
  "Flatten nested lists, components, and non-raw fragments into a flat list of renderable items."
  (let ((acc nil))
    (labels ((walk (x)
               (cond
                 ((null x))
                 ((consp x)
                  (walk (car x))
                  (walk (cdr x)))
                 ((typep x 'component)
                  (walk (expand-component x)))
                 ((and (typep x 'fragment)
                       (not (typep x 'raw-fragment)))
                  (walk (element-children x)))
                 (t (push x acc)))))
      (walk children))
    (nreverse acc)))

(defun inline-child-p (child)
  "Return T if a single CHILD should be rendered inline inside its parent tag."
  (or (stringp child)
      (numberp child)
      (typep child 'raw-fragment)))

(defun render-pretty-node (node stream depth)
  (cond
    ((null node))
    ((stringp node)
     (write-indent stream depth)
     (write-escaped-html-text node stream))
    ((numberp node)
     (write-indent stream depth)
     (princ node stream))
    ((consp node)
     (let ((items (collect-pretty-children node)))
       (loop for (item . rest) on items
             do (render-pretty-node item stream depth)
                (when rest (write-char #\Newline stream)))))
    ((typep node 'raw-fragment)
     (write-indent stream depth)
     (write-raw-children (element-children node) stream))
    ((typep node 'fragment)
     (let ((items (collect-pretty-children (element-children node))))
       (loop for (item . rest) on items
             do (render-pretty-node item stream depth)
                (when rest (write-char #\Newline stream)))))
    ((typep node 'self-closing-tag)
     (write-indent stream depth)
     (write-char #\< stream)
     (write-string (%tag-name node) stream)
     (write-props (element-props node) stream)
     (write-char #\> stream))
    ((typep node 'comment-element)
     (write-indent stream depth)
     (write-string "<!--" stream)
     (write-raw-children (element-children node) stream)
     (write-string "-->" stream))
    ((typep node 'tag)
     (when (typep node 'html-tag)
       (write-indent stream depth)
       (write-string "<!DOCTYPE html>" stream)
       (write-char #\Newline stream))
     (let ((name (%tag-name node))
           (items (collect-pretty-children (element-children node))))
       (write-indent stream depth)
       (write-char #\< stream)
       (write-string name stream)
       (write-props (element-props node) stream)
       (write-char #\> stream)
       (cond
         ((null items))
         ((and (null (rest items))
               (inline-child-p (first items)))
          (let ((only (first items)))
            (cond
              ((typep only 'raw-fragment)
               (write-raw-children (element-children only) stream))
              ((stringp only)
               (write-escaped-html-text only stream))
              ((numberp only)
               (princ only stream))
              (t
               (let ((rendered (render-almighty-object only)))
                 (cond
                   ((null rendered))
                   ((eq rendered only)
                    (write-escaped-html-text (princ-to-string rendered) stream))
                   (t
                    (render-compact rendered stream))))))))
         (t
          (write-char #\Newline stream)
          (dolist (item items)
            (render-pretty-node item stream (1+ depth))
            (write-char #\Newline stream))
          (write-indent stream depth)))
       (write-string "</" stream)
       (write-string name stream)
       (write-char #\> stream)))
    ((typep node 'component)
     (render-pretty-node (expand-component node) stream depth))
    (t
     (let ((rendered (render-almighty-object node)))
       (cond
         ((null rendered))
         ((eq rendered node)
          (write-indent stream depth)
          (write-escaped-html-text (princ-to-string rendered) stream))
         (t
          (render-pretty-node rendered stream depth)))))))

;;; Public rendering API

(defgeneric render-to-stream (node stream &key pretty)
  (:documentation "Render an ALMIGHTY-HTML element (or NIL, string, list, or custom object) directly to STREAM."))

(defmethod render-to-stream (node stream &key pretty)
  (if pretty
      (render-pretty-node node stream 0)
      (render-compact node stream))
  (values))

(defgeneric render-to-string (node &key pretty)
  (:documentation "Render an ALMIGHTY-HTML element (or NIL, string, list, or custom object) to an HTML string."))

(defmethod render-to-string (node &key pretty)
  (with-output-to-string (stream)
    (render-to-stream node stream :pretty pretty)))

(defmethod print-object ((element element) stream)
  (render-to-stream element stream :pretty *print-pretty*))
