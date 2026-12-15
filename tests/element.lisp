(in-package #:almighty-html/tests)

;;; ============================================================
;;; Element & Rendering tests
;;; ============================================================

(define-test element-types ()
  (assert-true (typep (create-element :div nil nil) 'tag))
  (assert-true (typep (create-element :html nil nil) 'html-tag))
  (assert-true (typep (create-element :img nil nil) 'self-closing-tag))
  (assert-true (typep (create-element :<> nil nil) 'fragment))
  (assert-true (typep (create-element :raw! nil nil) 'raw-fragment))
  (assert-true (typep (create-element :<!-- nil nil) 'comment-element))
  (assert-true (typep (create-element (lambda ()) nil nil) 'component))
  (assert-error 'error (create-element "div" nil nil)))

(define-test element-nested-and-nil-children ()
  (let ((elm (create-element :p
                             nil
                             (list "a"
                                   nil
                                   (list "b" (list nil "c"))
                                   (cons "d" "e")))))
    (assert-equal "<p>abcde</p>" (render-to-string elm))))

(define-test element-empty ()
  (assert-equal "<div></div>" (render-to-string (create-element :div nil nil))))

(define-test test-element-props ()
  (assert-equal "<div prop1=\"value1\" prop2></div>"
                (render-to-string (create-element :div
                                                  (list :prop1 "value1"
                                                        :prop2 t
                                                        :prop3 nil)
                                                  nil))))

(define-test element-props-escaping-and-case ()
  (assert-equal "<a href=\"/s?a=1&amp;b=2\" viewBox=\"0 0 24 24\"></a>"
                (render-to-string (create-element :a
                                                  (list :href "/s?a=1&b=2"
                                                        :|viewBox| "0 0 24 24")
                                                  nil))))

(define-test element-pretty-printing ()
  (assert-equal "<p>foo</p>"
                (render-to-string (create-element :p nil (list "foo")) :pretty t))
  (assert-equal (format nil "<p>~%  <span>foo</span>~%</p>")
                (render-to-string (create-element :p nil
                                                  (list (create-element :span nil (list "foo"))))
                                  :pretty t))
  (assert-equal (format nil "<p>~%  foo~%  <span>bar</span>~%</p>")
                (render-to-string (create-element :p nil
                                                  (list "foo"
                                                        (create-element :span nil (list "bar"))))
                                  :pretty t))
  (assert-equal "<p prop1=\"value1\" prop2>foo</p>"
                (render-to-string (create-element :p
                                                  (list :prop1 "value1" :prop2 t :prop3 nil)
                                                  (list "foo"))
                                  :pretty t)))

(define-test element-self-closing-and-html-tag ()
  (assert-equal "<img src=\"/bg.png\">"
                (render-to-string (create-element :img '(:src "/bg.png") nil) :pretty t))
  (assert-equal "<!DOCTYPE html><html lang=\"en\"></html>"
                (render-to-string (create-element :html '(:lang "en") nil)))
  (assert-equal (format nil "<!DOCTYPE html>~%<html lang=\"en\"></html>")
                (render-to-string (create-element :html '(:lang "en") nil) :pretty t)))

(define-test element-fragments-and-raw ()
  (let ((frg (create-element :<> nil
                             (list (create-element :li nil (list "bar"))
                                   (create-element :li nil (list "baz"))))))
    (assert-equal (format nil "<li>bar</li>~%<li>baz</li>")
                  (render-to-string frg :pretty t))
    (assert-equal (format nil "<ul>~%  <li>foo</li>~%  <li>bar</li>~%  <li>baz</li>~%  <li>brah</li>~%</ul>")
                  (render-to-string (create-element :ul nil
                                                    (list (create-element :li nil (list "foo"))
                                                          frg
                                                          (create-element :li nil (list "brah"))))
                                    :pretty t)))
  (assert-equal "<div>&lt;script&gt;alert(&#x27;x&#x27;)&lt;/script&gt;</div>"
                (render-to-string (create-element :div nil (list "<script>alert('x')</script>"))))
  (assert-equal "<script>alert('<< raw >>')</script>"
                (render-to-string (create-element :script nil
                                                  (create-element :raw! nil "alert('<< raw >>')"))))
  (assert-equal "<script>alert('<< raw >>')</script>"
                (render-to-string (create-element :script nil
                                                  (create-element :raw! nil "alert('<< raw >>')"))
                                  :pretty t)))

(define-test element-comments ()
  (assert-equal "<!-- hello -->"
                (render-to-string (</> (<!-- " hello "))))
  (assert-equal (format nil "<div>~%  <!-- note -->~%  <p>hi</p>~%</div>")
                (render-to-string (</> (div (<!-- " note ") (p "hi"))) :pretty t)))

(define-test element-minify-props-text ()
  (let ((elm (create-element :div
                             (list :x-data (format nil "{~%    open: false,~%    get isOpen() { return this.open },~%    toggle() { this.open = ! this.open },~%}"))
                             nil)))
    (assert-equal "<div x-data=\"{ open: false, get isOpen() { return this.open }, toggle() { this.open = ! this.open }, }\"></div>"
                  (render-to-string elm))
    ;; Opt out via *collapse-attribute-whitespace*
    (let ((*collapse-attribute-whitespace* nil))
      (assert-true (search (string #\Newline) (render-to-string elm))))))

(define-test element-render-to-stream-and-non-elements ()
  (assert-equal "" (render-to-string nil))
  (assert-equal "hello &amp; world" (render-to-string "hello & world"))
  (assert-equal "42" (render-to-string 42))
  (assert-equal "<li>1</li><li>2</li>"
                (render-to-string (list (</> (li 1)) nil (</> (li 2)))))
  (assert-equal "<p>streamed</p>"
                (with-output-to-string (s)
                  (render-to-stream (</> (p "streamed")) s))))

(defclass sample-user ()
  ((name :initarg :name :reader sample-user-name)))

(defmethod render-almighty-object ((u sample-user))
  (</> (span :class "user" (sample-user-name u))))

(define-test element-render-almighty-object ()
  (let ((u (make-instance 'sample-user :name "Alice & Bob")))
    (assert-equal "<div><span class=\"user\">Alice &amp; Bob</span></div>"
                  (render-to-string (</> (div u))))
    (assert-equal (format nil "<div>~%  <span class=\"user\">Alice &amp; Bob</span>~%</div>")
                  (render-to-string (</> (div u)) :pretty t))))

(defun test-comp1 (&key prop children)
  (create-element :div nil (list prop children)))

(defun test-comp2 (&rest props)
  (create-element :div nil (list (getf props :prop) (getf props :children))))

(defun test-comp3 (&rest props &key prop children &allow-other-keys)
  (create-element :div nil (list prop children (getf props :other-key))))

(define-test element-component-expansion ()
  (let ((elm (expand-component (create-element #'test-comp1 '(:prop "value") (list "child")))))
    (assert-eq :div (element-type elm))
    (assert-equal "<div>valuechild</div>" (render-to-string elm)))
  (let ((elm (expand-component (create-element #'test-comp2 '(:prop "value") (list "child")))))
    (assert-equal "<div>valuechild</div>" (render-to-string elm)))
  (let ((elm (expand-component (create-element #'test-comp3 '(:prop "value" :other-key "other") (list "child")))))
    (assert-equal "<div>valuechildother</div>" (render-to-string elm))))
