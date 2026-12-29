# sml-css

[![CI](https://github.com/sjqtentacles/sml-css/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-css/actions/workflows/ci.yml)

A small, typed **CSS model** in Standard ML: a `selector` / `declaration` /
`stylesheet` algebra with a **deterministic serializer** and a matching
**parser** that round-trips its own output. Pairs with
[`sml-html`](https://github.com/sjqtentacles/sml-html) for `style=""` attributes
and `<style>` blocks, and is the styling layer for
[`sml-tea`](https://github.com/sjqtentacles/sml-tea).

CSS as strings is easy to typo and impossible to type-check. This library models
selectors and declarations as data, so stylesheets are built with the type
checker watching, then rendered to **byte-identical** CSS on **MLton** and
**Poly/ML**: `render` preserves declaration and rule order exactly (no hashing or
reordering), and every real is emitted through `fmtReal` (always a decimal point,
a leading `-` never SML's `~`).

The central law is **`parse (render s) = s`** for every stylesheet in the
covered subset — tag/class/id atoms, descendant chains, selector groups, and
`property: value` declarations.

No dependencies, no FFI, no clock — same model in, same CSS out.

## API

```sml
structure Css : sig
  type decl = string * string                    (* (property, value) *)

  datatype selector =
      Tag of string                              (* div, a:hover, .btn:hover *)
    | Class of string                            (* .button    *)
    | Id of string                               (* #main      *)
    | Descendant of selector * selector          (* nav a      *)
    | Group of selector list                     (* h1, h2, h3 *)

  type rule = { selector : selector, decls : decl list }
  type stylesheet = rule list

  exception Css of string

  val renderSelector : selector -> string
  val escapeIdent    : string -> string          (* a name as a CSS identifier *)
  val render         : stylesheet -> string      (* deterministic, order-preserving *)
  val inline         : decl list -> string       (* for a style="" attribute *)
  val parse          : string -> stylesheet      (* inverse of render *)

  (* typed value helpers *)
  val px  : real -> string                       (* fmtReal + "px" *)
  val pct : real -> string                       (* fmtReal + "%"  *)
  val rgb : int * int * int -> string            (* "rgb(r, g, b)", clamped to 0..255 *)
  val fmtReal : real -> string
end
```

### Determinism rules

- **Order-preserving render.** `render` never sorts or hashes; rule and
  declaration order is exactly the order you build them in, so output is a pure
  function of input.
- **Forced-decimal reals.** `px`/`pct` format through `fmtReal` (always a
  decimal point, leading `-` not `~`): `px 4.0 = "4.0px"`, `px ~1.5 = "-1.5px"`.
- **Round-trip law.** `parse (render s) = s` on the covered subset, with
  selectors in canonical form: descendant chains nested to the right, and at most
  one `Group`, outermost, with two or more members. A `Group` under a
  `Descendant` is rendered distributed (`(a, b) c` becomes `a c, b c`).
- **Names.** `Class` and `Id` hold a plain name, which is escaped as CSSOM
  says: `Class "sm:flex"` renders as `.sm\:flex`, `Id "1a"` as `#\31 a`, and
  `parse` undoes it. `Tag` holds selector text and is written verbatim, so a
  pseudo-class or compound goes there: `Tag "a:hover"`, `Tag ".btn:hover"`.
- **Errors.** `Css` is raised by `parse` on malformed input, nested blocks and
  at-rule statements; by `render` on an empty `Group` or an empty name; and by
  the real formatters on NaN and infinities. Comments are dropped by `parse`.

### Example

```sml
open Css

val sheet =
  [ { selector = Tag "body"
    , decls = [("margin", "0"), ("color", rgb (34, 34, 34))] }
  , { selector = Group [Tag "h1", Tag "h2"]
    , decls = [("font-family", "sans-serif")] }
  , { selector = Descendant (Class "nav", Tag "a")
    , decls = [("padding", px 4.0), ("color", "#0077cc")] }
  ]

val css = render sheet
val true = (parse css = sheet)            (* the round-trip law *)

(* inline declarations for a style="" attribute *)
val "margin: 0; padding: 4px" = inline [("margin", "0"), ("padding", "4px")]
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` writes
[`assets/style.css`](assets/style.css) (byte-identical on both compilers):

```css
body {
  margin: 0;
  font-family: system-ui, sans-serif;
  color: rgb(34, 34, 34);
}

.card {
  padding: 16.0px;
  border-radius: 8.0px;
  background: #ffffff;
  box-shadow: 0 1px 3px rgba(0, 0, 0, 0.1);
}

.card h2 {
  margin: 0 0 8.0px 0;
  font-size: 20.0px;
}

.btn, .card button {
  padding: 8.0px 12.0px;
  color: #ffffff;
  background: rgb(0, 119, 204);
  border: none;
  cursor: pointer;
}
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo (writes assets/style.css)
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-css
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-css/css.mlb` from your own `.mlb`
(MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML (Variant A)
lib/github.com/sjqtentacles/sml-css/
  css.sig        CSS signature
  css.sml        serializer + parser
  sources.mlb    ordered source list
  css.mlb        public basis
examples/
  demo.sml       component stylesheet -> assets/style.css
test/
  harness.sml    shared assertion harness
  test.sml       golden render, round-trip, selector, helper vectors (104 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

104 deterministic checks: `px`/`pct`/`rgb`/`fmtReal` formatting; selector
rendering (tag/class/id, descendant chains, groups, escaped names); `inline`; the golden
stylesheet render; the round-trip law `parse (render s) = s`; parser tolerance of
irregular whitespace and trailing semicolons; strings, parentheses and comments
in the parser; and the `Css` exception on malformed input. Run `make all-tests` to verify identical output under both
compilers.

## License

MIT. See [LICENSE](LICENSE).
