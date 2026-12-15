# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

`ALMIGHTY-HTML` is a dependency-free, component-oriented Common Lisp HTML5/SVG DSL (compatible with `vend` without `package-inferred-system`). It also ships a built-in HTML parser (`almighty-html/parser`) used to convert real HTML files into the DSL's s-expression form.

## ASDF systems

Single `almighty-html.asd` defining `almighty-html` (zero external runtime dependencies, pure ANSI CL + UIOP) and `almighty-html/tests` (depends on `lisp-unit2`). The HTML parser lives inside the main system as the `parser` module (`src/parser/*.lisp`) so downstream consumers (notably `vend`) don't have to discover a second system.

## Common commands

```lisp
;; Load
(asdf:load-system :almighty-html)

;; Run full test suite (core DSL/renderer + parser tests via lisp-unit2)
(asdf:test-system :almighty-html)
;; or directly:
(almighty-html/tests:run-all-tests)
(almighty-html/parser/tests:run-all-tests)
```

There is a local MCP server (`cl-mcp`, see `.mcp.json`) exposing REPL eval, file ops, and test running for a live SBCL image at `http://127.0.0.1:3000/mcp`. Prefer it over shelling out a fresh SBCL when iterating.

## Architecture

### DSL pipeline (`src/`)

The user-facing entry point is the `</>` macro (`dsl.lisp`). It accepts one or more forms (multiple forms are implicitly wrapped in `<>`) and rewrites expressions when the head symbol is:

1. an explicitly qualified external symbol of `almighty-html/builtin` (escape hatch when a component shadows an HTML tag),
2. a registered component defined via `define-component`,
3. any symbol whose name matches an external symbol of `almighty-html/web-components` (registered via `register-web-components`), or
4. any symbol whose name matches an external symbol of `almighty-html/builtin` (the full HTML5 + SVG + special tag list in `builtin.lisp`).

Anything else is left alone and evaluated as ordinary Lisp — this is what lets you embed `if`, `loop`, `let`, etc. inline. Nested DSL usage requires another `</>` call.

Tags are bound by `deftag` → `def</>` to macros that split literal keyword props (including `:@` prop spreads) and statically known non-plist children at macroexpansion time, falling back to runtime `parse-body` only for dynamic first-argument plists. `create-element` (`element.lisp`) constructs lightweight `defstruct` elements: `tag`, `html-tag`, `self-closing-tag` (void elements derived from `almighty-html/parser/dom:*void-elements*`), `fragment` (`:<>`), `raw-fragment` (`:raw!`), `comment-element` (`:<!--`), or `component` (when type is a function).

Rendering is built on direct-to-stream `render-to-stream` (`:pretty nil` compact fast path and `:pretty t` indented path), with `render-to-string` and `print-object` delegating to it. Text and attributes are escaped directly to the stream via chunked writers in `utils.lisp` (`write-escaped-html-text`, `write-escaped-html-attribute`); `*collapse-attribute-whitespace*` controls collapsing whitespace in attribute values. Custom CLOS objects can specialize `render-almighty-object`.

`define-component` accepts any non-keyword symbol name by default (or enforces a user-configured prefix when `*component-prefix*` is set, e.g. `"ui-"` or `"ac-"`) and props declared with `&key` and/or `&rest` (or empty). It registers the component in `*components*`, defines `%name` holding the body, and binds `name` as a tag macro whose element type is `(fdefinition ',%name)`.

### Parser pipeline (`src/parser/`)

Hand-written recursive descent, designed for browser-emitted (well-formed) HTML, not adversarial input. Load order in `almighty-html.asd`: `utils` → `parser` (`dom` → `input-stream` → `serializer` → `parser` → `package`) → `element` → `dsl` → `builtin` → `web-components` → `converter` → `main`. Import from `almighty-html/parser`, not the internal parser sub-packages, from outside the parser module.

- `dom.lisp` — WHATWG-style node classes (`document-node`, `element-node`, `text-node`, `comment-node`, `doctype-node`) and tree mutators.
- `input-stream.lisp` — character stream with lookahead and zero-copy LF fast path.
- `parser.lisp` — `parse-html` entry point with hash-table entity/tag lookups.
- `serializer.lisp` — `serialize-node` (to HTML) and `lispify-node` / `write-lispified-node` (to almighty-html s-exprs).

### Converter (`src/converter.lisp`)

`convert-html-to-almighty source &optional output-path (indent 2)` accepts a pathname/filename or `document-node`, parses if needed, and either writes the lispified output to `output-path` or returns the string when `output-path` is omitted.

## Conventions worth knowing

- `almighty-html/builtin` uses `(:use)` so HTML/SVG tags like `time`, `map`, `symbol`, `set`, and `search` are normal uppercase external symbols without colliding with `COMMON-LISP`.
- Mixed-case pipe-escaped keywords like `:|viewBox|` preserve their exact casing when rendered; all-uppercase keywords are downcased and cached.
- Void elements have a single source of truth in `almighty-html/parser/dom:*void-elements*`.
