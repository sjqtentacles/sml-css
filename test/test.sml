(* Tests for sml-css: deterministic serialization + round-tripping parser.

   The headline laws are a fixed golden render string and the round-trip
   `parse (render s) = s`. All vectors are hand-computed and deterministic. *)

structure Tests =
struct
  open Harness
  open Css

  (* A small, representative stylesheet exercising every selector form and the
     real/color value helpers. *)
  val sheet : Css.stylesheet =
    [ { selector = Tag "body"
      , decls = [("margin", "0"), ("font-family", "sans-serif")] }
    , { selector = Group [Tag "h1", Tag "h2"]
      , decls = [("color", rgb (34, 34, 34))] }
    , { selector = Descendant (Class "nav", Tag "a")
      , decls = [("padding", px 4.0), ("color", "#0077cc")] }
    ]

  val golden =
      "body {\n" ^
      "  margin: 0;\n" ^
      "  font-family: sans-serif;\n" ^
      "}\n" ^
      "\n" ^
      "h1, h2 {\n" ^
      "  color: rgb(34, 34, 34);\n" ^
      "}\n" ^
      "\n" ^
      ".nav a {\n" ^
      "  padding: 4.0px;\n" ^
      "  color: #0077cc;\n" ^
      "}\n"

  (* Structural equality for stylesheets, for clearer round-trip assertions. *)
  fun sheetEq (a : Css.stylesheet, b : Css.stylesheet) = (a = b)

  fun runAll () =
    let
      (* ---- value helpers ---- *)
      val () = section "value helpers"
      val () = checkString "px integer" ("10.0px", px 10.0)
      val () = checkString "px fractional" ("2.5px", px 2.5)
      val () = checkString "px negative" ("-1.5px", px ~1.5)
      val () = checkString "px zero" ("0.0px", px 0.0)
      val () = checkString "pct" ("50.0%", pct 50.0)
      val () = checkString "rgb" ("rgb(255, 128, 0)", rgb (255, 128, 0))
      val () = checkString "fmtReal neg zero stays 0.0" ("0.0", fmtReal ~0.0)

      (* ---- selector rendering ---- *)
      val () = section "selectors"
      val () = checkString "tag" ("div", renderSelector (Tag "div"))
      val () = checkString "class" (".btn", renderSelector (Class "btn"))
      val () = checkString "id" ("#main", renderSelector (Id "main"))
      val () = checkString "descendant"
                 ("nav ul li", renderSelector
                                 (Descendant (Tag "nav",
                                    Descendant (Tag "ul", Tag "li"))))
      val () = checkString "group"
                 ("h1, .lead, #top", renderSelector
                                       (Group [Tag "h1", Class "lead", Id "top"]))

      (* ---- inline ---- *)
      val () = section "inline"
      val () = checkString "inline pairs"
                 ("margin: 0; padding: 4px",
                  inline [("margin", "0"), ("padding", "4px")])
      val () = checkString "inline single"
                 ("color: red", inline [("color", "red")])
      val () = checkString "inline empty" ("", inline [])

      (* ---- render golden ---- *)
      val () = section "render"
      val () = checkString "golden stylesheet" (golden, render sheet)
      val () = checkString "render empty sheet" ("", render [])

      (* ---- parse ---- *)
      val () = section "parse"
      val parsed = parse golden
      val () = check "round-trip parse (render s) = s" (sheetEq (sheet, parsed))
      val () = checkString "render . parse . render = render"
                 (golden, render (parse golden))

      (* parse tolerates extra/irregular whitespace and a trailing semicolon *)
      val messy = "  div   .item {color:red;  background : #fff ;}\n\n"
      val parsedMessy = parse messy
      val () = checkString "parse normalizes via re-render"
                 (".item is descendant of div re-rendered",
                  (case parsedMessy of
                       [{ selector = Descendant (Tag "div", Class "item"),
                          decls = [("color", "red"), ("background", "#fff")] }] =>
                         ".item is descendant of div re-rendered"
                     | _ => "MISMATCH"))

      val () = check "parse empty string" (parse "" = [])
      val () = check "parse whitespace only" (parse "   \n\t " = [])

      (* malformed: declaration without a colon *)
      val () = checkRaises "parse raises on missing colon"
                 (fn () => parse "div { color red; }")
    in
      ()
    end

  fun run () = (reset (); runAll (); Harness.run ())
end
