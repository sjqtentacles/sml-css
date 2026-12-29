(* css.sig

   A small, typed CSS model with a deterministic serializer and a matching
   parser, designed to pair with `sml-html` (the `style=""` attribute and
   `<style>` blocks) and to round-trip its own output.

   Everything is pure and DETERMINISTIC: `render` is a pure function of its
   input (declaration and rule order are preserved exactly, never reordered by
   a hash), and reals are emitted through `fmtReal` (always a decimal point, a
   leading "-" never SML's "~"), so the same stylesheet produces byte-identical
   CSS on MLton and Poly/ML.

   The central law is `parse (render s) = s` for every stylesheet `s` in the
   covered subset (tag/class/id atoms, descendant chains, selector groups, and
   `property: value` declarations). Selectors come back in canonical form:
   descendant chains nested to the right, and at most one `Group`, outermost,
   with two or more members. A `Group` under a `Descendant` is rendered
   distributed, so `(a, b) c` becomes `a c, b c`. A NUL in a class or id name
   comes back as U+FFFD, since CSS text cannot hold one. *)

signature CSS =
sig
  (* A single declaration: (property, value), e.g. ("color", "#ff0000"). *)
  type decl = string * string

  datatype selector =
      Tag of string                              (* e.g.  div, a:hover, .btn:hover *)
    | Class of string                            (* e.g.  .button    *)
    | Id of string                               (* e.g.  #main      *)
    | Descendant of selector * selector          (* e.g.  nav  a     *)
    | Group of selector list                     (* e.g.  h1, h2, h3 *)

  type rule = { selector : selector, decls : decl list }
  type stylesheet = rule list

  (* Raised by `parse` on malformed or unsupported input, by the renderers on a
     selector with an empty name or an empty `Group`, and by the real formatters
     on NaN and infinities. *)
  exception Css of string

  (* Render a selector to its CSS text (no surrounding braces). `Class` and
     `Id` hold a plain name, which is escaped: `Class "sm:flex"` is `.sm\:flex`.
     `Tag` holds selector text, which is written verbatim, so `Tag "a:hover"`
     and `Tag ".btn:hover"` work as expected. *)
  val renderSelector : selector -> string

  (* A name escaped as a CSS identifier (CSSOM "serialize an identifier"), for
     use in the text of a `Tag`: `Tag ("." ^ escapeIdent "sm:flex" ^ ":hover")`.
     Bytes from 128 up are taken as UTF-8 and kept. *)
  val escapeIdent : string -> string

  (* Render a whole stylesheet to a deterministic, human-readable CSS string.
     Rule and declaration order is preserved; reals go through `fmtReal`. *)
  val render : stylesheet -> string

  (* Render a declaration list for an inline `style=""` attribute:
       inline [("margin","0"),("padding","4px")] = "margin: 0; padding: 4px"  *)
  val inline : decl list -> string

  (* Parse CSS text back into a stylesheet. Inverse of `render` on the covered
     subset. Strings, parentheses and comments are respected; comments are
     dropped. A lone class or id is a `Class` or `Id` with its escapes undone;
     any other atom, such as `a:hover` or `.a.b`, is a `Tag` with its text.
     Raises `Css` on malformed input, and on nested blocks and at-rule
     statements, which the model cannot represent. *)
  val parse : string -> stylesheet

  (* Typed value helpers (a small, greppable subset). *)
  val px  : real -> string                       (* fmtReal + "px"  *)
  val pct : real -> string                       (* fmtReal + "%"   *)
  val rgb : int * int * int -> string            (* "rgb(r, g, b)", clamped to 0..255 *)

  (* The canonical forced-decimal real formatter (decimal point always present,
     leading "-" never "~"). Raises `Css` on NaN and infinities. Shared determinism convention with sml-svg. *)
  val fmtReal : real -> string
end
