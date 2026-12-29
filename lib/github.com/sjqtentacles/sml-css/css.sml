(* css.sml -- typed CSS model: deterministic serializer + round-tripping parser.

   Representation is the obvious one: a `stylesheet` is a list of `rule`s, each a
   selector paired with an ordered list of `(property, value)` declarations.
   `render` preserves order exactly (no hashing/reordering) so output is a pure
   function of input, and `parse` is its inverse on the covered subset. *)

structure Css :> CSS =
struct
  type decl = string * string

  datatype selector =
      Tag of string
    | Class of string
    | Id of string
    | Descendant of selector * selector
    | Group of selector list

  type rule = { selector : selector, decls : decl list }
  type stylesheet = rule list

  exception Css of string

  (* ---- forced-decimal real formatting (sml-svg convention) ---- *)
  fun fmtReal r =
    if not (Real.isFinite r) then raise Css "non-finite real" else
    let
      val s = Real.fmt (StringCvt.FIX (SOME 6)) (Real.abs r)
      val (intPart, fracPart) =
        case String.fields (fn c => c = #".") s of
            a :: b :: _ => (a, b)
          | [a] => (a, "")
          | [] => ("0", "")
      val fracTrimmed =
        let
          fun dropZeros [] = [#"0"]
            | dropZeros (c :: cs) = if c = #"0" then dropZeros cs else c :: cs
        in
          String.implode (List.rev (dropZeros (List.rev (String.explode fracPart))))
        end
      val mag = intPart ^ "." ^ fracTrimmed
      val isZero =
        List.all (fn c => c = #"0") (String.explode intPart) andalso fracTrimmed = "0"
      val sign = if r < 0.0 andalso not isZero then "-" else ""
    in
      sign ^ mag
    end

  fun px r = fmtReal r ^ "px"
  fun pct r = fmtReal r ^ "%"
  (* Components are clamped to 0..255, as CSS does with out-of-range ones. *)
  fun rgb (r, g, b) =
    let fun comp c = Int.toString (Int.max (0, Int.min (255, c)))
    in "rgb(" ^ comp r ^ ", " ^ comp g ^ ", " ^ comp b ^ ")" end

  (* ---- string helpers ---- *)
  fun trim s =
    let
      val cs = String.explode s
      fun dropLead [] = []
        | dropLead (c :: rest) = if Char.isSpace c then dropLead rest else c :: rest
      val front = dropLead cs
      val back = List.rev (dropLead (List.rev front))
    in String.implode back end

  fun indexOf (c, s) =
    let
      val n = String.size s
      fun go i = if i >= n then NONE
                 else if String.sub (s, i) = c then SOME i else go (i + 1)
    in go 0 end

  (* ---- identifiers ---- *)

  fun isIdentChar c =
    c >= #"\128" orelse Char.isAlphaNum c orelse c = #"-" orelse c = #"_"

  (* CSSOM "serialize an identifier". The space ends a hex escape. *)
  fun escapeIdent s =
    let
      fun hex c = "\\" ^ String.map Char.toLower (Int.fmt StringCvt.HEX (Char.ord c)) ^ " "
      fun esc (i, c) =
        if c = #"\000" then "\239\191\189"                 (* U+FFFD *)
        else if c < #" " orelse c = #"\127" then hex c
        else if Char.isDigit c
                andalso (i = 0 orelse (i = 1 andalso String.sub (s, 0) = #"-"))
        then hex c
        else if s = "-" then "\\-"
        else if isIdentChar c then String.str c
        else "\\" ^ String.str c
    in
      String.concat (List.tabulate (String.size s, fn i => esc (i, String.sub (s, i))))
    end

  (* The index after the escape whose backslash is at i: up to six hex digits
     and one whitespace character that ends them, or any one character. *)
  fun skipEscape (s, i) =
    let
      val n = String.size s
      fun at (j, c) = j < n andalso String.sub (s, j) = c
      fun digits j =
        if j < n andalso j < i + 7 andalso Char.isHexDigit (String.sub (s, j))
        then digits (j + 1) else j
      val j = digits (i + 1)
    in
      if j = i + 1 then Int.min (n, i + 2)
      else if at (j, #"\r") andalso at (j + 1, #"\n") then j + 2
      else if j < n andalso Char.contains " \t\n\r\f" (String.sub (s, j)) then j + 1
      else j
    end

  (* The UTF-8 bytes of a code point; U+FFFD for one that CSS does not allow. *)
  fun utf8 cp =
    let
      fun chars bytes = String.implode (List.map Char.chr bytes)
      fun low k = 128 + (cp div k) mod 64
    in
      if cp = 0 orelse cp > 0x10FFFF orelse (cp >= 0xD800 andalso cp <= 0xDFFF)
      then "\239\191\189"
      else if cp < 0x80 then chars [cp]
      else if cp < 0x800 then chars [192 + cp div 64, low 1]
      else if cp < 0x10000 then chars [224 + cp div 4096, low 64, low 1]
      else chars [240 + cp div 262144, low 4096, low 64, low 1]
    end

  (* The name that s spells as exactly one CSS identifier, escapes undone. *)
  fun unescapeIdent s =
    let
      val n = String.size s
      fun hexValue j =
        let val c = Char.toLower (String.sub (s, j))
        in if Char.isDigit c then Char.ord c - 48 else Char.ord c - 87 end
      fun starts i =
        i < n andalso
        (String.sub (s, i) = #"\\"
         orelse (isIdentChar (String.sub (s, i))
                 andalso not (Char.isDigit (String.sub (s, i)))))
      fun value (j, stop, acc) =
        if j < stop andalso Char.isHexDigit (String.sub (s, j))
        then value (j + 1, stop, acc * 16 + hexValue j) else acc
      fun go (i, acc) =
        if i >= n then SOME (String.concat (List.rev acc))
        else if isIdentChar (String.sub (s, i))
        then go (i + 1, String.str (String.sub (s, i)) :: acc)
        else if String.sub (s, i) <> #"\\" orelse i + 1 >= n
                orelse Char.contains "\n\r\f" (String.sub (s, i + 1)) then NONE
        else
          let val stop = skipEscape (s, i)
          in go (stop,
                 (if Char.isHexDigit (String.sub (s, i + 1))
                  then utf8 (value (i + 1, stop, 0))
                  else String.str (String.sub (s, i + 1))) :: acc)
          end
    in
      if starts 0 andalso (String.sub (s, 0) <> #"-" orelse starts 1)
      then go (0, []) else NONE
    end

  (* ---- rendering ---- *)
  (* The comma-separated alternatives of a selector, each a chain of atoms. CSS
     has no grouping inside a chain, so a Group under a Descendant is
     distributed: (a, b) c is "a c, b c". *)
  fun chains (Tag t) = [[named ("", t)]]
    | chains (Class c) = [[named (".", escapeIdent c)]]
    | chains (Id i) = [[named ("#", escapeIdent i)]]
    | chains (Descendant (a, b)) =
        let val bs = chains b
        in List.concat (List.map (fn x => List.map (fn y => x @ y) bs) (chains a)) end
    | chains (Group []) = raise Css "empty selector group"
    | chains (Group sels) = List.concat (List.map chains sels)
  and named (_, "") = raise Css "empty name in selector"
    | named (prefix, name) = prefix ^ name

  fun renderSelector sel =
    String.concatWith ", " (List.map (String.concatWith " ") (chains sel))

  fun renderDecl (prop, value) = "  " ^ prop ^ ": " ^ value ^ ";\n"

  fun renderRule ({ selector, decls } : rule) =
    renderSelector selector ^ " {\n"
    ^ String.concat (List.map renderDecl decls)
    ^ "}\n"

  fun render (sheet : stylesheet) =
    String.concatWith "\n" (List.map renderRule sheet)

  fun inline (decls : decl list) =
    String.concatWith "; " (List.map (fn (p, v) => p ^ ": " ^ v) decls)

  (* ---- scanning ---- *)

  (* True if the '(' at index i opens an unquoted url(...), whose contents are
     raw text: quotes, comments and nested '(' mean nothing there. *)
  fun opensRawUrl (s, i) =
    let
      val n = String.size s
      fun isIdent c = Char.isAlphaNum c orelse c = #"-" orelse c = #"_"
      fun firstArg j =
        if j < n andalso Char.isSpace (String.sub (s, j)) then firstArg (j + 1) else j
      val j = firstArg (i + 1)
    in
      i >= 3 andalso String.map Char.toLower (String.substring (s, i - 3, 3)) = "url"
      andalso (i = 3 orelse not (isIdent (String.sub (s, i - 4))))
      andalso not (j < n andalso Char.contains "\"'" (String.sub (s, j)))
    end

  (* The index after the item starting at i, where a quoted string, an escaped
     character and a parenthesised group each count as one item. *)
  fun skipItem (s, i) =
    let
      val n = String.size s
      (* past a backslash and what it escapes; CR LF is one newline *)
      fun afterEscape j =
        if j + 2 < n andalso String.sub (s, j + 1) = #"\r"
           andalso String.sub (s, j + 2) = #"\n" then j + 3
        else j + 2
      fun string (q, j) =
        if j >= n orelse String.sub (s, j) = #"\n" then raise Css "unterminated string"
        else if String.sub (s, j) = q then j + 1
        else if String.sub (s, j) = #"\\" then string (q, afterEscape j)
        else string (q, j + 1)
      fun group (raw, j) =
        if j >= n then raise Css "expected ')'"
        else if String.sub (s, j) = #")" then j + 1
        else if raw andalso String.sub (s, j) <> #"\\" then group (raw, j + 1)
        else group (raw, skipItem (s, j))
    in
      case String.sub (s, i) of
          #"\\" => skipEscape (s, i)
        | #"(" => group (opensRawUrl (s, i), i + 1)
        | c => if c = #"\"" orelse c = #"'" then string (c, i + 1) else i + 1
    end

  (* The first index from i on, outside strings and parentheses, whose
     character satisfies p; the size of s if there is none. *)
  fun findTop p (s, i) =
    if i >= String.size s then String.size s
    else if p (String.sub (s, i)) then i
    else findTop p (s, skipItem (s, i))

  (* String.fields, but splitting only outside strings and parentheses. *)
  fun splitTop p s =
    let
      val n = String.size s
      fun go (i, acc) =
        let
          val j = findTop p (s, i)
          val acc = String.substring (s, i, j - i) :: acc
        in if j >= n then List.rev acc else go (j + 1, acc) end
    in go (0, []) end

  (* Replace each comment by a space (it separates tokens). An unterminated one
     runs to the end of the input. *)
  fun stripComments s =
    let
      val n = String.size s
      fun at (i, c) = i < n andalso String.sub (s, i) = c
      fun afterComment i =
        if i >= n then n
        else if at (i, #"*") andalso at (i + 1, #"/") then i + 2
        else afterComment (i + 1)
      fun go (i, acc) =
        if i >= n then String.concat (List.rev acc)
        else if at (i, #"/") andalso at (i + 1, #"*")
        then go (afterComment (i + 2), " " :: acc)
        else
          let
            (* step into ordinary parentheses, which may hold comments *)
            val j = if at (i, #"(") andalso not (opensRawUrl (s, i)) then i + 1
                    else skipItem (s, i)
          in go (j, String.substring (s, i, j - i) :: acc) end
    in go (0, []) end

  (* ---- parsing ---- *)

  val unsupported = "at-rules and nested blocks are not supported"

  (* An atom is a single class or id, or else a Tag holding the text as it
     stands: a tag name, or a compound such as `.btn:hover`. *)
  fun parseAtom a =
    let
      fun named make =
        if String.size a = 1 then raise Css "empty name in selector"
        else case unescapeIdent (String.extract (a, 1, NONE)) of
                 SOME name => make name
               | NONE => Tag a
    in
      if a = "" then raise Css "empty selector atom"
      else
        case String.sub (a, 0) of
            #"." => named Class
          | #"#" => named Id
          | _    => Tag a
    end

  (* A chain of atoms separated by whitespace becomes a right-nested
     `Descendant` (the canonical form `render` emits). *)
  fun parseChain raw =
    case List.filter (fn s => s <> "") (splitTop Char.isSpace raw) of
        [] => raise Css "empty selector"
      | [single] => parseAtom single
      | atoms =>
          let
            fun fold [] = raise Css "empty selector"
              | fold [last] = parseAtom last
              | fold (a :: rest) = Descendant (parseAtom a, fold rest)
          in fold atoms end

  fun parseSelectorText raw =
    (* not trimmed: the space at the end of "\\31 " belongs to the name *)
    case splitTop (fn c => c = #",") raw of
        [] => raise Css "empty selector"
      | [single] => parseChain single
      | parts => Group (List.map parseChain parts)

  fun parseDecls block =
    let
      val parts = splitTop (fn c => c = #";") block
      fun one piece =
        let val p = trim piece
        in
          if p = "" then NONE
          else
            case indexOf (#":", p) of
                NONE => raise Css ("declaration without ':' : " ^ p)
              | SOME i =>
                  SOME ( trim (String.substring (p, 0, i))
                       , trim (String.extract (p, i + 1, NONE)) )
        end
    in List.mapPartial one parts end

  fun parse text =
    let
      val input = stripComments text
      val n = String.size input
      fun skipWs i =
        if i < n andalso Char.isSpace (String.sub (input, i)) then skipWs (i + 1)
        else i
      fun missing c = raise Css ("expected '" ^ String.str c ^ "'")
      fun slice (i, j) = String.substring (input, i, j - i)
      fun loop (i, acc) =
        let val i = skipWs i
        in
          if i >= n then List.rev acc
          else
            let
              val open_ = findTop (fn c => Char.contains "{};" c) (input, i)
              val () =
                if open_ >= n then missing #"{"
                else case String.sub (input, open_) of
                         #"{" => ()
                       | #";" => raise Css unsupported
                       | _ => missing #"{"
              val close = findTop (fn c => Char.contains "{}" c) (input, open_ + 1)
              val () =
                if close >= n then missing #"}"
                else if String.sub (input, close) = #"{" then raise Css unsupported
                else ()
              val rule = { selector = parseSelectorText (slice (i, open_))
                         , decls = parseDecls (slice (open_ + 1, close)) }
            in loop (close + 1, rule :: acc) end
        end
    in loop (0, []) end
end
