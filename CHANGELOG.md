# Changelog

All notable changes to `almighty-html` are documented in this file.

## [2.0.0] - 2026-12-15

### Breaking Changes
- **Active `map`, `time`, `symbol`, `set`, and `search` tags inside `</>`**: `almighty-html/builtin` now uses `(:use)` so `map`, `time`, `symbol`, `set`, and `search` are normal uppercase external symbols instead of lowercase pipe-escaped symbols (`|map|`, `|time|`, `|symbol|`, `|set|`). Inside `</>`, forms headed by these names now expand to HTML/SVG tags rather than falling through to `cl:map`, `cl:time`, or `cl:search`.
- **Attribute escaping now escapes `&`, `<`, and `>`**: `escape-html-attribute` previously escaped only `"`. Callers that manually pre-escaped entities in attribute strings (e.g., `"/a?x=1&amp;y=2"`) should pass raw strings (`"/a?x=1&y=2"`) to avoid double-escaping.
- **Text escaping simplified**: Text content now escapes `&`, `<`, `>`, `"`, and `'` only (no longer escaping `/`, `` ` ``, and `=` to `&#x2F;`, `&grave;`, `&#x3D;`).
- **Compact `<!DOCTYPE html>` output**: `html-tag` no longer emits a trailing newline after `<!DOCTYPE html>` when `:pretty nil` (`<!DOCTYPE html><html>...`); `:pretty t` continues to emit the newline.
- **Component `:prop nil` values preserved**: Inline `:key nil` props are no longer stripped by `parse-body`, so components with non-`nil` defaults (e.g., `(&key (open t))`) now receive `nil` when explicitly passed `:open nil`.
- **Reserved `:@` spread key**: `:@` in keyword props now spreads a dynamic plist instead of emitting a literal `@` attribute.
- **`lispify-node` / `convert-html-to-almighty` formatting**: Fixed indentation and leading-newline bugs; generated s-expressions now properly indent by `indent` spaces per level without a leading newline.
- **Internal `almighty-html/element` changes**:
  - Replaced CLOS `defclass` element types with `defstruct` (`element`, `tag`, `html-tag`, `self-closing-tag`, `fragment`, `raw-fragment`, `comment-element`, `component`). Code that subclassed these via `defclass` or constructed them with `make-instance` should use `create-element`.
  - Removed dead `style-tag` class.
  - HTML tags and fragments flatten children lazily during rendering rather than in `create-element` (`component` `:children` remains pre-flattened).
  - Fixed `render-almight-object` export typo to `render-almighty-object`.

### Added
- **`render-to-stream`** (`node stream &key pretty`) for zero-copy streaming HTML output directly to any character stream; `render-to-string` and `render-to-stream` now also accept `nil`, strings, numbers, lists, and custom Lisp objects.
- **Multi-form `</>`**: passing multiple forms to `(</> form1 form2 ...)` implicitly wraps them in a fragment (`<>`).
- **Explicit prop spreading (`:@`)**: combine static inline props with dynamic plists via `(a :class "btn" :@ extra-props "Click")`, with later keys overriding earlier ones without duplicate HTML attributes.
- **Prop helpers**: exported `without-props` and `merge-props` for ergonomic component prop forwarding.
- **Configurable `*component-prefix*`**: optional special variable (default `nil`) allowing users to enforce their preferred component naming convention (e.g., `"ac-"` or `"ui-"`) in `define-component`.
- **HTML comments & `<search>` builtin**: added `<!--` comment tag and standard HTML5 `<search>` element.
- **Mixed-case attribute/tag preservation**: pipe-escaped keywords such as `:|viewBox|` or `:|attributeName|` preserve their exact casing instead of being lowercased.
- **Configurable attribute whitespace collapsing**: exported `*collapse-attribute-whitespace*` (default `t`) so callers can opt out when verbatim whitespace is needed inside attributes.
- **Wired `render-almighty-object` protocol**: specialize `render-almighty-object` on custom CLOS classes to embed domain objects directly inside `</>` forms.
- **Optional output path in `convert-html-to-almighty`**: omitting `output-path` returns the lispified s-expression string directly.
- **Complete `almighty-html/parser` facade**: re-exported DOM constructors and mutators (`make-document`, `make-element`, `make-text-node`, `make-comment-node`, `make-doctype-node`, `append-child`, `insert-child-before`, `remove-child`, `last-child`, `document-doctype`, `document-quirks-mode`).
- **Revived & wired test suite**: added `test-op` integration to `almighty-html.asd` so `(asdf:test-system :almighty-html)` runs both the updated `lisp-unit2` core/DSL/renderer tests and HTML parser tests.

### Changed
- **Zero external runtime dependencies**: dropped `str` (and transitive `cl-ppcre`/`cl-change-case`) and `alexandria` from `almighty-html`—the library now depends only on ANSI Common Lisp and `uiop`.
- **Component registration**: `define-component` now registers components in a registry instead of requiring an `ac-` prefix. Existing `ac-*` components continue to work, while unrelated `ac-*` helper functions are no longer hijacked by `</>`.
- **Improved `clsx`**: now ignores empty strings `""` and flattens nested lists.
- **Simplified codebase**: unified HTML escaping between the DSL and parser serializer, unified the void-element list from `almighty-html/parser/dom:*void-elements*`, and merged duplicated `parse-children`/`parse-nodes` loops in the parser.

### Performance
- Replaced `format` + CL pretty-printer directives (`~@<...~:>`) with direct-to-stream compact and indented pretty renderers.
- Replaced per-character hash-table escaping + `(string c)` allocations and per-tag `str:collapse-whitespaces` regex calls with single-pass chunked `write-string` stream escapers.
- Switched element representations to lightweight `defstruct` types with cached HTML tag/attribute names and O(1) void-tag lookup.
- Added compile-time prop/children splitting for literal keyword props and statically known non-plist children, plus lazy child traversal for tags/fragments.
- Added parser fast paths: zero-copy `preprocess-input` for LF-only inputs and hash-table lookups for named entities, void tags, and raw-text tags.
- Benchmark (200-row component table on SBCL 2.6.10): compact rendering improved from 0.401s / 367.5 MB consed to 0.045s / 68.4 MB consed (~8.9× faster, 5.4× less memory); pretty rendering improved from 0.057s / 74.7 MB consed to 0.007s / 14.2 MB consed (~8.1× faster, 5.2× less memory).

### Fixed
- Fixed `plist-p` misclassifying `nil` or non-keyword symbol lists as props and crashing on dotted lists.
- Fixed `define-component` crashing in `subseq` on short (<3 character) names and updated its stale docstring.
- Fixed `clear-web-components` mutating the package while iterating via `do-external-symbols`.
- Fixed `read-file-to-string` in `converter.lisp` producing trailing `#\Null` characters on multi-byte UTF-8 files by replacing it with `uiop:read-file-string`.
- Fixed `parse-markup-declaration` checking `pos` instead of `(1+ pos)` when detecting `<!--`.
- Fixed `parse-comment` prematurely terminating comments containing `--` not followed by `>`.
- Fixed `resolve-named-ref` erroneously expanding unterminated prefixes such as `&copycat`.
