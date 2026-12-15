(defsystem "almighty-html"
  :version "2.0.0"
  :description "Component-oriented HTML DSL with a built-in HTML parser"
  :author "Micah Killian, Akira Tempaku, Bo Yao"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :pathname "src"
  :serial t
  :components ((:file "utils")
               (:module "parser"
                :serial t
                :components ((:file "dom")
                             (:file "input-stream")
                             (:file "serializer")
                             (:file "parser")
                             (:file "package")))
               (:file "element")
               (:file "dsl")
               (:file "builtin")
               (:file "web-components")
               (:file "converter")
               (:file "main"))
  :in-order-to ((test-op (test-op "almighty-html/tests"))))

(defsystem "almighty-html/tests"
  :description "Tests for almighty-html"
  :depends-on (#:almighty-html #:lisp-unit2)
  :serial t
  :components ((:module "tests/parser"
                :serial t
                :components ((:file "package")
                             (:file "dom-tests")
                             (:file "tree-builder-tests")
                             (:file "integration-tests")))
               (:module "tests/html"
                :serial t
                :depends-on ("tests/parser")
                :components ((:file "html-file-tests")))
               (:module "tests"
                :serial t
                :depends-on ("tests/parser")
                :components ((:file "utils")
                             (:file "element")
                             (:file "dsl"))))
  :perform (test-op (o c)
             (uiop:symbol-call :almighty-html/tests :run-all-tests)))
