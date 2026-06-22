(* demo.sml - build a small component stylesheet with the typed model, render it
   deterministically to assets/style.css, and prove it round-trips by parsing it
   back and re-rendering (byte-identical on MLton and Poly/ML). *)

open Css

val sheet : Css.stylesheet =
  [ { selector = Tag "body"
    , decls = [ ("margin", "0")
              , ("font-family", "system-ui, sans-serif")
              , ("color", rgb (34, 34, 34)) ] }
  , { selector = Class "card"
    , decls = [ ("padding", px 16.0)
              , ("border-radius", px 8.0)
              , ("background", "#ffffff")
              , ("box-shadow", "0 1px 3px rgba(0, 0, 0, 0.1)") ] }
  , { selector = Descendant (Class "card", Tag "h2")
    , decls = [ ("margin", "0 0 " ^ px 8.0 ^ " 0")
              , ("font-size", px 20.0) ] }
  , { selector = Group [Class "btn", Descendant (Class "card", Tag "button")]
    , decls = [ ("padding", px 8.0 ^ " " ^ px 12.0)
              , ("color", "#ffffff")
              , ("background", rgb (0, 119, 204))
              , ("border", "none")
              , ("cursor", "pointer") ] }
  ]

val css = render sheet

(* The round-trip law in action: parsing then re-rendering yields the same bytes. *)
val roundtrips = (render (parse css) = css)

val () =
  let val os = TextIO.openOut "assets/style.css"
  in TextIO.output (os, css); TextIO.closeOut os end

val () = print css
val () = print ("\n(* parse (render s) round-trips: "
                ^ Bool.toString roundtrips ^ " *)\n")
