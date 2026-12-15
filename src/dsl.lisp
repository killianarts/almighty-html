(defpackage #:almighty-html/dsl
  (:use #:cl)
  (:import-from #:almighty-html/utils
                #:merge-props)
  (:import-from #:almighty-html/element
                #:create-element)
  (:export #:</>
           #:deftag
           #:register-web-components
           #:clear-web-components
           #:define-component
           #:component-p
           #:*component-prefix*))
(in-package #:almighty-html/dsl)

;;; Component registry

(defvar *component-prefix* nil
  "Optional string (or symbol) prefix enforced on component names by DEFINE-COMPONENT.
When NIL (the default), any non-keyword symbol is allowed.
When set to a non-empty string (e.g., \"ac-\" or \"ui-\"), DEFINE-COMPONENT signals
an error unless the component name starts with that prefix (case-insensitive).")

(defparameter *components*
  (make-hash-table :test #'eq #+sbcl :synchronized #+sbcl t)
  "Registry of symbols defined via DEFINE-COMPONENT.")

(defun component-p (sym)
  "Return T if SYM was registered as a component via DEFINE-COMPONENT."
  (and (symbolp sym) (gethash sym *components*) t))

;;; </> macro

(defmacro </> (&body forms)
  "Automatically detect HTML tags, registered Web Components, and user-defined components.
All other expressions are evaluated as regular Lisp forms.
When multiple forms are supplied, they are implicitly wrapped in a fragment (<>).
To create ALMIGHTY-HTML elements within a nested Lisp form, use `</>` again."
  (cond
    ((null forms) nil)
    ((null (rest forms)) (detect-elements (first forms)))
    (t (detect-elements (cons (find-symbol "<>" :almighty-html/builtin) forms)))))

(defun external-symbol (sym package)
  (let ((pkg (find-package package)))
    (when pkg
      (multiple-value-bind (s kind)
          (find-symbol (string sym) pkg)
        (and (eq kind :external) s)))))

(defun detect-head (head)
  (when (and (symbolp head) (not (keywordp head)))
    (let ((builtin-pkg (find-package :almighty-html/builtin)))
      (cond
        ;; Explicit builtin package qualification (e.g., almighty-html/builtin:button)
        ((and builtin-pkg (eq (symbol-package head) builtin-pkg))
         (external-symbol head builtin-pkg))
        ;; Registered user components take precedence over builtin HTML tags
        ((component-p head) head)
        ;; Registered web components
        ((external-symbol head :almighty-html/web-components))
        ;; Builtin HTML/SVG/special tags
        (builtin-pkg
         (external-symbol head builtin-pkg))))))

(defun detect-elements (form)
  (or (and (consp form)
           (listp (rest form))
           (let ((detected-head (detect-head (first form))))
             (and detected-head
                  (cons detected-head (mapcar #'detect-elements (rest form))))))
      form))

;;; Compile-time & runtime prop/children parsing

(defun statically-non-plist-form-p (form)
  "Return T if FORM is statically known not to evaluate to a dynamic props plist."
  (or (stringp form)
      (numberp form)
      (characterp form)
      (eq form t)
      (null form)
      (and (consp form)
           (symbolp (first form))
           (let ((pkg (symbol-package (first form))))
             (or (eq pkg (find-package :almighty-html/builtin))
                 (eq pkg (find-package :almighty-html/web-components))
                 (component-p (first form)))))))

(defun expand-keyword-props (body)
  "Partition BODY starting with keyword props (including :@ spread) into
(VALUES props-expr children-forms) at macroexpansion time."
  (let ((chunks nil)
        (static-pairs nil)
        (has-spread nil)
        (rest body))
    (flet ((flush-static ()
             (when static-pairs
               (push `(list ,@(nreverse static-pairs)) chunks)
               (setf static-pairs nil))))
      (loop while (and (consp rest)
                       (keywordp (car rest))
                       (consp (cdr rest)))
            for k = (car rest)
            for v = (cadr rest)
            do (setf rest (cddr rest))
               (if (eq k :@)
                   (progn
                     (flush-static)
                     (setf has-spread t)
                     (push v chunks))
                   (progn
                     (push k static-pairs)
                     (push v static-pairs))))
      (flush-static)
      (setf chunks (nreverse chunks))
      (let ((props-expr
              (cond
                ((null chunks) nil)
                ((null (rest chunks)) (first chunks))
                (has-spread `(merge-props ,@chunks))
                (t (first chunks)))))
        (values props-expr rest)))))

(defun expand-element-form (element-type body)
  (cond
    ((null body)
     `(create-element ,element-type nil nil))
    ((keywordp (first body))
     (multiple-value-bind (props-expr children-forms)
         (expand-keyword-props body)
       `(create-element ,element-type
                        ,props-expr
                        ,(when children-forms `(list ,@children-forms)))))
    ((statically-non-plist-form-p (first body))
     `(create-element ,element-type nil (list ,@body)))
    (t
     `(%create-element ,element-type ,@body))))

;;; def</> macro

(defmacro def</> (name element-type)
  ;; Use a macro instead of a function to allow semantic indentation and compile-time prop parsing.
  `(defmacro ,name (&body body)
     (expand-element-form ',element-type body)))

(defun %create-element (type &rest body)
  (multiple-value-bind (props children)
      (parse-body body)
    (create-element type props children)))

(defun plist-p (obj)
  "Return T if OBJ is a non-empty proper property list with keyword keys."
  (and (consp obj)
       (loop for tail = obj then (cddr tail)
             while tail
             always (and (consp tail)
                         (keywordp (car tail))
                         (consp (cdr tail))))))

(defun parse-body (body)
  (cond
    ;; Empty body
    ((null body)
     (values nil nil))
    ;; First arg is a dynamic keyword plist
    ((plist-p (first body))
     (values (first body) (rest body)))
    ;; Inline keyword props (including :@ spread), preserving NIL values for components
    ((keywordp (first body))
     (let ((chunks nil)
           (static-pairs nil)
           (has-spread nil)
           (rest body))
       (flet ((flush-static ()
                (when static-pairs
                  (push (nreverse static-pairs) chunks)
                  (setf static-pairs nil))))
         (loop while (and (consp rest)
                          (keywordp (car rest))
                          (consp (cdr rest)))
               for k = (car rest)
               for v = (cadr rest)
               do (setf rest (cddr rest))
                  (if (eq k :@)
                      (progn
                        (flush-static)
                        (setf has-spread t)
                        (push v chunks))
                      (progn
                        (push k static-pairs)
                        (push v static-pairs))))
         (flush-static)
         (setf chunks (nreverse chunks))
         (let ((props (cond
                        ((null chunks) nil)
                        ((null (rest chunks)) (first chunks))
                        (has-spread (apply #'merge-props chunks))
                        (t (first chunks)))))
           (values props rest)))))
    ;; No props
    (t (values nil body))))

;;; Tag & Web Component registration

(defmacro deftag (name)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (def</> ,name ,(intern (string name) :keyword))))

(defmacro register-web-components (&rest names)
  (let ((pkg (find-package :almighty-html/web-components)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       ,@(mapcan (lambda (name)
                   (let ((sym (intern (string name) pkg)))
                     (list `(deftag ,sym)
                           `(export ',sym ',pkg))))
                 names))))

(defun clear-web-components ()
  (let ((pkg (find-package :almighty-html/web-components))
        (syms nil))
    (do-external-symbols (sym pkg)
      (push sym syms))
    (dolist (sym syms)
      (unintern sym pkg))))

;;; Component definition

(defun component-name-matches-prefix-p (name prefix)
  (let* ((prefix-str (string prefix))
         (plen (length prefix-str))
         (name-str (symbol-name name)))
    (or (zerop plen)
        (and (>= (length name-str) plen)
             (string-equal prefix-str name-str :end2 plen)))))

(defmacro define-component (name props &body body)
  "Define an ALMIGHTY-HTML component:
- name: any non-keyword symbol (must start with *COMPONENT-PREFIX* if non-NIL)
- props: must be empty or declared using &key, &rest, or both;
         the `children` key receives the component's flattened child elements
- body: returns an ALMIGHTY-HTML element, string, list, or NIL"
  (unless (and (symbolp name) (not (keywordp name)))
    (error "Component name must be a non-keyword symbol, got ~s." name))
  (when (and *component-prefix*
             (not (component-name-matches-prefix-p name *component-prefix*)))
    (error "Component name ~a must start with configured prefix ~s."
           name (string *component-prefix*)))
  (unless (or (null props)
              (member '&key props)
              (member '&rest props))
    (error "Component properties must be declared using &key, &rest, or both."))
  (let ((%name (intern (concatenate 'string "%" (symbol-name name))
                       (symbol-package name))))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setf (gethash ',name *components*) t)
       (defun ,%name ,props ,@body)
       (def</> ,name (fdefinition ',%name)))))
