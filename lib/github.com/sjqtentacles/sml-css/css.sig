(* css.sig

   A small, typed CSS model with a deterministic serializer and a matching
   parser, designed to pair with `sml-html` (the `style=""` attribute and
   `<style>` blocks) and to round-trip its own output.

   Everything is pure and DETERMINISTIC: `render` is a total function of its
   input (declaration and rule order are preserved exactly, never reordered by
   a hash), and reals are emitted through `fmtReal` (always a decimal point, a
   leading "-" never SML's "~"), so the same stylesheet produces byte-identical
   CSS on MLton and Poly/ML.

   The central law is `parse (render s) = s` for every stylesheet `s` in the
   covered subset (tag/class/id atoms, descendant chains, selector groups, and
   `property: value` declarations). Descendant chains round-trip in their
   right-nested canonical form. *)

signature CSS =
sig
  (* A single declaration: (property, value), e.g. ("color", "#ff0000"). *)
  type decl = string * string

  datatype selector =
      Tag of string                              (* e.g.  div        *)
    | Class of string                            (* e.g.  .button    *)
    | Id of string                               (* e.g.  #main      *)
    | Descendant of selector * selector          (* e.g.  nav  a     *)
    | Group of selector list                     (* e.g.  h1, h2, h3 *)

  type rule = { selector : selector, decls : decl list }
  type stylesheet = rule list

  (* Raised by `parse` on malformed input. *)
  exception Css of string

  (* Render a selector to its CSS text (no surrounding braces). *)
  val renderSelector : selector -> string

  (* Render a whole stylesheet to a deterministic, human-readable CSS string.
     Rule and declaration order is preserved; reals go through `fmtReal`. *)
  val render : stylesheet -> string

  (* Render a declaration list for an inline `style=""` attribute:
       inline [("margin","0"),("padding","4px")] = "margin: 0; padding: 4px"  *)
  val inline : decl list -> string

  (* Parse CSS text back into a stylesheet. Inverse of `render` on the covered
     subset. Raises `Css` on malformed input. *)
  val parse : string -> stylesheet

  (* Typed value helpers (a small, greppable subset). *)
  val px  : real -> string                       (* fmtReal + "px"  *)
  val pct : real -> string                       (* fmtReal + "%"   *)
  val rgb : int * int * int -> string            (* "rgb(r, g, b)"  *)

  (* The canonical forced-decimal real formatter (decimal point always present,
     leading "-" never "~"). Shared determinism convention with sml-svg. *)
  val fmtReal : real -> string
end
