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

      (* Report an unexpected exception as a failed check, not an aborted run. *)
      fun raisesCss name f =
        check name ((ignore (f ()); false) handle Css _ => true | _ => false)
      fun parses name (expected : Css.stylesheet, text) =
        check name ((parse text = expected) handle _ => false)
      fun one (s, ds) = [{ selector = s, decls = ds }]

      (* ---- out-of-range numbers ---- *)
      val () = section "out-of-range numbers"
      val () = checkString "rgb clamps" ("rgb(0, 0, 255)", rgb (~1, 0, 300))
      val () = checkString "rgb bounds kept" ("rgb(0, 255, 254)", rgb (0, 255, 254))
      val inf = Real.posInf
      val () = raisesCss "px NaN" (fn () => px (inf - inf))
      val () = raisesCss "pct +inf" (fn () => pct inf)
      val () = raisesCss "fmtReal -inf" (fn () => fmtReal (~ inf))

      (* ---- strings and parentheses ---- *)
      val () = section "strings and parentheses"
      val () = parses "brace in a string"
                 (one (Tag "a", [("content", "\"}\"")]), "a { content: \"}\"; }")
      val () = parses "semicolon in single quotes"
                 (one (Tag "a", [("content", "';{'"), ("top", "0")]),
                  "a { content: ';{'; top: 0; }")
      val () = parses "escaped quote in a string"
                 (one (Tag "a", [("content", "\"\\\"}\"")]), "a { content: \"\\\"}\"; }")
      val () = parses "line continuation, LF"
                 (one (Tag "a", [("content", "\"x\\\ny\"")]), "a { content: \"x\\\ny\"; }")
      val () = parses "line continuation, CR LF"
                 (one (Tag "a", [("content", "\"x\\\r\ny\"")]),
                  "a { content: \"x\\\r\ny\"; }")
      val () = raisesCss "CR LF without a backslash"
                 (fn () => parse "a { content: \"x\r\ny\"; }")
      val () = parses "data url"
                 (one (Tag "a", [("background", "url(data:image/png;base64,AAAA)")]),
                  "a { background: url(data:image/png;base64,AAAA); }")
      val () = parses "nested parentheses"
                 (one (Tag "a", [("x", "f(g(;);)"), ("y", "1")]), "a { x: f(g(;);); y: 1 }")
      val () = parses "comma inside a selector's parentheses"
                 (one (Group [Tag "a:not(.b, .c)", Tag "d"], []), "a:not(.b, .c), d { }")
      val quoted = one (Tag "a", [("content", "\"} ; /* x */ {\"")])
      val () = check "round-trip of a quoted value"
                 ((parse (render quoted) = quoted) handle _ => false)
      val () = raisesCss "unterminated string" (fn () => parse "a { x: 'b; }\nc { y: 'd'; }")
      val () = raisesCss "unterminated parenthesis" (fn () => parse "a { x: (b; }")

      (* ---- nested blocks and at-rules ---- *)
      val () = section "nested blocks and at-rules"
      val () = raisesCss "media block"
                 (fn () => parse "@media print { a { color: red; } } b { top: 0; }")
      val () = raisesCss "nested rule" (fn () => parse "a { b: c; d { e: f; } }")
      val () = raisesCss "at-rule statement" (fn () => parse "@import \"x\"; a { top: 0; }")
      val () = raisesCss "stray close brace" (fn () => parse "} b { top: 0; }")
      val () = raisesCss "missing close brace" (fn () => parse "a { top: 0;")

      (* ---- comments ---- *)
      val () = section "comments"
      val () = parses "before a rule" (one (Tag "a", [("color", "red")]), "/* x */ a { color: red; }")
      val () = parses "in a block"
                 (one (Tag "a", [("color", "red")]), "a { color: red; /* was: blue; } */ }")
      val () = parses "separates tokens"
                 (one (Tag "a", [("margin", "1px 2px")]), "a { margin: 1px/**/2px; }")
      val () = parses "quote inside a comment" (one (Tag "a", []), "/* it's */ a { }")
      val () = parses "inside parentheses"
                 (one (Tag "a", [("x", "f(1, 2)")]), "a { x: f(1,/*)*/2); }")
      val () = parses "not in a string"
                 (one (Tag "a", [("x", "'/* y */'")]), "a { x: '/* y */'; }")
      val () = parses "not in an unquoted url"
                 (one (Tag "a", [("x", "url(//h/*.png)")]), "a { x: url(//h/*.png); }")
      val () = parses "unterminated comment runs to the end"
                 (one (Tag "a", []), "a { } /* b { }")

      (* ---- selectors that parse could not invert ---- *)
      val () = section "canonical selectors"
      val () = raisesCss "empty group" (fn () => render (one (Group [], [])))
      val () = raisesCss "group with an empty group" (fn () => renderSelector (Group [Tag "a", Group []]))
      val () = raisesCss "empty tag" (fn () => renderSelector (Tag ""))
      val () = raisesCss "empty class" (fn () => renderSelector (Class ""))
      val () = raisesCss "empty id" (fn () => renderSelector (Descendant (Tag "a", Id "")))
      val () = raisesCss "parse empty class" (fn () => parse ". { }")
      val () = checkString "group before a descendant"
                 ("a c, b c", renderSelector (Descendant (Group [Tag "a", Tag "b"], Tag "c")))
      val () = checkString "group after a descendant"
                 ("a b, a c", renderSelector (Descendant (Tag "a", Group [Tag "b", Tag "c"])))
      val () = checkString "nested groups flatten"
                 ("a, b, c", renderSelector (Group [Tag "a", Group [Tag "b", Tag "c"]]))
      val () = checkString "left-nested chain"
                 ("a b c", renderSelector (Descendant (Descendant (Tag "a", Tag "b"), Tag "c")))
      val () = checkString "names stay verbatim" ("a:hover", renderSelector (Tag "a:hover"))

      (* ---- escaped names ---- *)
      val () = section "escaped names"
      val () = checkString "names are written as given" (".btn:hover", renderSelector (Class "btn:hover"))
      val () = checkString "an escaped name is not escaped again"
                 (".sm\\:flex", renderSelector (Class "sm\\:flex"))
      val () = checkString "class with a colon"
                 (".sm\\:flex", renderSelector (Class (escapeIdent "sm:flex")))
      val () = checkString "id with a leading digit" ("#\\31 a", renderSelector (Id (escapeIdent "1a")))
      val () = checkString "digit after a leading hyphen" ("-\\31 a", escapeIdent "-1a")
      val () = checkString "later digits kept" ("a1-2_", escapeIdent "a1-2_")
      val () = checkString "two leading hyphens kept" ("--1", escapeIdent "--1")
      val () = checkString "lone hyphen" ("\\-", escapeIdent "-")
      val () = checkString "control characters" ("a\\a \\7f b", escapeIdent "a\n\127b")
      val () = checkString "NUL" ("\239\191\189", escapeIdent "\000")
      val () = checkString "UTF-8 kept" ("\195\169", escapeIdent "\195\169")
      val () = checkString "slash" ("w-1\\/2", escapeIdent "w-1/2")
      val () = raisesCss "empty name stays empty" (fn () => renderSelector (Class (escapeIdent "")))
      val names = ["sm:flex", "1a", "1", "-1", "-", "--1", "a b", " ", "a ", "a,b", "a{b}", ";",
                   "/*x*/", "\"", "'", "(", "url(", "\\", "\\31 a", "a.b", "#", "9\n\t\r\f\v",
                   "\127", "\226\130\172", "@media"]
      val () = List.app
        (fn n =>
          let
            val e = escapeIdent n
            val s = one (Group [Class e, Descendant (Id e, Tag "b"), Descendant (Tag "b", Id e)], [])
                    @ one (Class e, [("top", "0")])
          in check ("round-trip of " ^ String.toString n) ((parse (render s) = s) handle _ => false) end)
        names
      val () = parses "the whitespace that ends a hex escape: six digits, CR LF, tab"
                 (one (Group [Class "\\000061b", Class "\\31\r\nb", Class "\\31\tc"], []),
                  ".\\000061b, .\\31\r\nb, .\\31\tc { }")
      val () = parses "a hex escape has at most six digits"
                 (one (Descendant (Class "\\0000611", Tag "b"), []), ".\\0000611 b { }")
      val () = parses "compounds are a class or id"
                 (one (Group [Class "btn:hover", Class "a.b", Id "x[y]"], []),
                  ".btn:hover, .a.b, #x[y] { }")
    in
      ()
    end

  fun run () = (reset (); runAll (); Harness.run ())
end
