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
  fun rgb (r, g, b) =
    "rgb(" ^ Int.toString r ^ ", " ^ Int.toString g ^ ", " ^ Int.toString b ^ ")"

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

  (* ---- rendering ---- *)
  fun renderSelector (Tag t) = t
    | renderSelector (Class c) = "." ^ c
    | renderSelector (Id i) = "#" ^ i
    | renderSelector (Descendant (a, b)) =
        renderSelector a ^ " " ^ renderSelector b
    | renderSelector (Group sels) =
        String.concatWith ", " (List.map renderSelector sels)

  fun renderDecl (prop, value) = "  " ^ prop ^ ": " ^ value ^ ";\n"

  fun renderRule ({ selector, decls } : rule) =
    renderSelector selector ^ " {\n"
    ^ String.concat (List.map renderDecl decls)
    ^ "}\n"

  fun render (sheet : stylesheet) =
    String.concatWith "\n" (List.map renderRule sheet)

  fun inline (decls : decl list) =
    String.concatWith "; " (List.map (fn (p, v) => p ^ ": " ^ v) decls)

  (* ---- parsing ---- *)

  (* An atom is a tag/class/id token. *)
  fun parseAtom raw =
    let val a = trim raw
    in
      if a = "" then raise Css "empty selector atom"
      else
        case String.sub (a, 0) of
            #"." => Class (String.extract (a, 1, NONE))
          | #"#" => Id (String.extract (a, 1, NONE))
          | _    => Tag a
    end

  (* A chain of atoms separated by whitespace becomes a right-nested
     `Descendant` (the canonical form `render` emits). *)
  fun parseChain raw =
    case List.filter (fn s => s <> "") (String.tokens Char.isSpace raw) of
        [] => raise Css "empty selector"
      | [single] => parseAtom single
      | atoms =>
          let
            fun fold [] = raise Css "empty selector"
              | fold [last] = parseAtom last
              | fold (a :: rest) = Descendant (parseAtom a, fold rest)
          in fold atoms end

  fun parseSelectorText raw =
    case List.map trim (String.fields (fn c => c = #",") raw) of
        [] => raise Css "empty selector"
      | [single] => parseChain single
      | parts => Group (List.map parseChain parts)

  fun parseDecls block =
    let
      val parts = String.fields (fn c => c = #";") block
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

  fun parse input =
    let
      val n = String.size input
      fun skipWs i =
        if i < n andalso Char.isSpace (String.sub (input, i)) then skipWs (i + 1)
        else i
      fun readUntil (c, i) =
        let
          fun go j =
            if j >= n then raise Css ("expected '" ^ String.str c ^ "'")
            else if String.sub (input, j) = c then j
            else go (j + 1)
          val j = go i
        in (String.substring (input, i, j - i), j + 1) end
      fun loop (i, acc) =
        let val i = skipWs i
        in
          if i >= n then List.rev acc
          else
            let
              val (selText, i1) = readUntil (#"{", i)
              val (declText, i2) = readUntil (#"}", i1)
              val rule = { selector = parseSelectorText selText
                         , decls = parseDecls declText }
            in loop (i2, rule :: acc) end
        end
    in loop (0, []) end
end
