(in-package #:almighty-html/tests)

;;; ============================================================
;;; DSL & Component tests
;;; ============================================================

(define-component ac-box (&key title children)
  (</>
    (div :class "box"
      (when title (</> (h2 title)))
      children)))

(define-component ui-badge (&key (visible t) (label "New") children)
  (when visible
    (</> (span :class "badge" label children))))

(define-component card (&rest props &key title children &allow-other-keys)
  (</>
    (article :class "card" :@ (without-props props :title :children)
      (h3 title)
      (div :class "body" children))))

(define-test dsl-basic-and-multi-form ()
  (assert-equal "<div></div>" (render-to-string (</> (div))))
  (assert-equal "<div id=\"a\" class=\"b\"><p>hi</p></div>"
                (render-to-string (</> (div :id "a" :class "b" (p "hi")))))
  ;; Multi-form </> wraps implicitly in fragment
  (assert-equal "<li>1</li><li>2</li>"
                (render-to-string (</> (li "1") (li "2"))))
  (assert-equal nil (</>)))

(define-test dsl-shadowed-builtins-work ()
  ;; time, map, symbol, set, search must all work inside </>
  (assert-equal "<time datetime=\"2026-12-15\">Today</time>"
                (render-to-string (</> (time :datetime "2026-12-15" "Today"))))
  (assert-equal "<map name=\"m\"><area shape=\"rect\"></map>"
                (render-to-string (</> (map :name "m" (area :shape "rect")))))
  (assert-equal "<svg><symbol id=\"icon\"></symbol><set attributeName=\"x\"></set></svg>"
                (render-to-string (</> (svg (symbol :id "icon") (set :|attributeName| "x")))))
  (assert-equal "<search><input type=\"search\"></search>"
                (render-to-string (</> (search (input :type "search"))))))

(define-test dsl-dynamic-props-and-spread ()
  ;; Dynamic plist as first arg
  (let ((props '(:class "btn" :href "/go")))
    (assert-equal "<a class=\"btn\" href=\"/go\">Go</a>"
                  (render-to-string (</> (a props "Go")))))
  ;; Leading NIL child must NOT be mistaken for props
  (assert-equal "<div><p>after</p></div>"
                (render-to-string (</> (div (when nil (</> (p "never"))) (p "after")))))
  ;; Explicit :@ spread combined with static props (later overrides earlier)
  (let ((extra '(:class "override" :data-id "9")))
    (assert-equal "<a class=\"override\" href=\"/\" data-id=\"9\">Link</a>"
                  (render-to-string (</> (a :class "base" :href "/" :@ extra "Link")))))
  ;; Explicit :@ spread alone
  (let ((extra '(:id "solo")))
    (assert-equal "<div id=\"solo\">ok</div>"
                  (render-to-string (</> (div :@ extra "ok"))))))

(define-test dsl-components-with-and-without-prefix ()
  ;; Traditional ac- prefix still works
  (assert-equal "<div class=\"box\"><h2>Hi</h2><p>Body</p></div>"
                (render-to-string (</> (ac-box :title "Hi" (p "Body")))))
  ;; Prefix-free components work
  (assert-equal "<span class=\"badge\">New</span>"
                (render-to-string (</> (ui-badge))))
  ;; Explicit NIL prop preserves NIL instead of falling back to default T!
  (assert-equal ""
                (render-to-string (</> (ui-badge :visible nil))))
  ;; Component with rest prop forwarding via :@ and without-props
  (assert-equal "<article class=\"card\" id=\"c1\" data-x=\"1\"><h3>Title</h3><div class=\"body\"><p>Hello</p></div></article>"
                (render-to-string (</> (card :title "Title" :id "c1" :data-x "1" (p "Hello")))))
  ;; Component receives flattened children list
  (let ((elm (</> (ac-box (loop for i from 1 to 3 collect (</> (p i)))))))
    (assert-eql 3 (length (element-children elm)))
    (assert-equal "<div class=\"box\"><p>1</p><p>2</p><p>3</p></div>"
                  (render-to-string elm))))

(define-test dsl-non-component-ac-function-not-hijacked ()
  (flet ((ac-helper (x) (format nil "val:~a" x)))
    (assert-equal "<p>val:7</p>"
                  (render-to-string (</> (p (ac-helper 7)))))))

(define-test dsl-component-prefix-enforcement ()
  (assert-eq nil *component-prefix*)
  ;; Short names work when prefix is NIL
  (assert-true (macroexpand-1 '(define-component x () (</> (span "ok")))))
  ;; Enforcing a custom prefix rejects non-matching and short names
  (let ((*component-prefix* "ui-"))
    (assert-true (macroexpand-1 '(define-component ui-panel (&key children)
                                   (</> (div children)))))
    (assert-error 'error (macroexpand-1 '(define-component panel () (</> (div)))))
    (assert-error 'error (macroexpand-1 '(define-component a () (</> (div)))))))

(define-component custom-header (&key children)
  (</> (almighty-html/builtin:header :class "site-header" children)))

(define-test dsl-explicit-builtin-qualification ()
  (assert-equal "<header class=\"site-header\"><h1>Top</h1></header>"
                (render-to-string (</> (custom-header (h1 "Top"))))))

(define-test dsl-web-components ()
  (register-web-components my-widget my-child)
  (unwind-protect
      (assert-equal "<my-widget prop=\"1\"><my-child></my-child></my-widget>"
                    (render-to-string (eval '(</> (my-widget :prop "1" (my-child))))))
    (clear-web-components)))

(define-test dsl-parser-and-converter-fixes ()
  ;; Comment containing '--' not followed by '>'
  (let* ((doc (almighty-html/parser:parse-html "<div><!-- a -- b --></div>"))
         (div (first (almighty-html/parser:get-elements-by-tag-name doc "div")))
         (c (aref (almighty-html/parser:node-children div) 0)))
    (assert-true (typep c 'almighty-html/parser:comment-node))
    (assert-equal " a -- b " (almighty-html/parser:comment-data c)))
  ;; '<!-foo>' is bogus comment, not misparsed as '<!--'
  (let* ((doc (almighty-html/parser:parse-html "<!-foo><p>ok</p>"))
         (p (first (almighty-html/parser:get-elements-by-tag-name doc "p"))))
    (assert-equal "ok" (almighty-html/parser:inner-text p)))
  ;; Unterminated entity like '&copycat' is NOT turned into '©cat'
  (let* ((doc (almighty-html/parser:parse-html "<p>&copycat</p>"))
         (p (first (almighty-html/parser:get-elements-by-tag-name doc "p"))))
    (assert-equal "&copycat" (almighty-html/parser:inner-text p)))
  ;; lispify-node respects indent and level properly (no hardcoded 1 1, no leading newline)
  (let ((doc (almighty-html/parser:parse-html "<div><p>hi</p><span>x</span></div>")))
    (assert-equal (format nil "(div~%  (p \"hi\")~%  (span \"x\"))")
                  (almighty-html/parser:lispify-node doc :indent 2))
    (assert-equal "(div (p \"hi\") (span \"x\"))"
                  (almighty-html/parser:lispify-node doc :indent nil))
    ;; convert-html-to-almighty with optional output-path omitted returns string
    (assert-equal (format nil "(div~%  (p \"hi\")~%  (span \"x\"))")
                  (convert-html-to-almighty doc))))
