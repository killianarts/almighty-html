(defpackage #:almighty-html/tests
  (:use #:cl
        #:lisp-unit2
        #:almighty-html)
  (:import-from #:almighty-html/utils
                #:escape-html-attribute
                #:escape-html-text-content
                #:write-escaped-html-text
                #:write-escaped-html-attribute)
  (:import-from #:almighty-html/element
                #:element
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
                #:expand-component)
  (:import-from #:almighty-html/dsl
                #:component-p)
  (:export #:run-all-tests))

(in-package #:almighty-html/tests)

(defun run-all-tests ()
  "Run both DSL/core tests and HTML parser tests, signaling an error on failures."
  (let* ((core-results (run-tests :package :almighty-html/tests))
         (parser-results (run-tests :package :almighty-html/parser/tests)))
    (print-summary core-results)
    (print-summary parser-results)
    (let ((failures (+ (length (failed core-results))
                       (length (errors core-results))
                       (length (failed parser-results))
                       (length (errors parser-results)))))
      (when (> failures 0)
        (error "Test suite failed with ~d failure~:p/error~:p." failures)))
    t))

;;; ============================================================
;;; Utils tests
;;; ============================================================

(define-test utils-escape-html-attribute ()
  (assert-equal "&quot;foo&quot;" (escape-html-attribute "\"foo\""))
  (assert-equal "/search?a=1&amp;b=2" (escape-html-attribute "/search?a=1&b=2"))
  (assert-equal "&lt;a&gt; &amp; &quot;b&quot;" (escape-html-attribute "<a> & \"b\""))
  (assert-equal 42 (escape-html-attribute 42)))

(define-test utils-escape-html-attribute-collapse-whitespace ()
  (assert-equal "a b c"
                (escape-html-attribute (format nil "a~%   b~c  c" #\Tab)
                                       :collapse-whitespace t))
  (assert-equal "btn btn-primary"
                (escape-html-attribute "btn btn-primary" :collapse-whitespace t)))

(define-test utils-escape-html-text-content ()
  (assert-equal "&amp;&lt;&gt;&quot;&#x27;"
                (escape-html-text-content "&<>\"'"))
  (assert-equal "a/b=c"
                (escape-html-text-content "a/b=c"))
  (assert-equal "plain text"
                (escape-html-text-content "plain text")))

(define-test utils-clsx ()
  (assert-equal "btn primary" (clsx "btn" nil "primary"))
  (assert-equal "btn primary" (clsx "btn" "" nil "primary" ""))
  (assert-equal "btn a b c" (clsx "btn" (list "a" nil "" (list "b")) "c"))
  (assert-equal "" (clsx nil "" nil)))

(define-test utils-without-props ()
  (assert-equal '(:id "x" :class "btn")
                (without-props '(:id "x" :variant :primary :class "btn" :children ("hi"))
                               :variant :children)))

(define-test utils-merge-props ()
  (assert-equal '(:class "override" :id "a" :role "button")
                (merge-props '(:class "base" :id "a")
                             nil
                             '(:class "override" :role "button"))))
