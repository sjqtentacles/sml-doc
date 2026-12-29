(* doc.sml - see doc.sig *)

structure Doc :> DOC =
struct
  open Ast

  type item = { kind : string, name : string, detail : string, doc : string }
  type modul = { kind : string, name : string, doc : string, items : item list }

  (* ---- small rendering helpers (reusing PpAst.ppTy for types) ---- *)

  fun tv [] = ""
    | tv [a] = a ^ " "
    | tv xs = "(" ^ String.concatWith ", " xs ^ ") "

  fun conStr (c, NONE) = c
    | conStr (c, SOME t) = c ^ " of " ^ PpAst.ppTy t

  fun datbindStr ({tyvars, name, cons} : datbind) =
    "datatype " ^ tv tyvars ^ name ^ " = "
    ^ String.concatWith " | " (List.map conStr cons)

  (* Signature and structure expressions in one line; a body is elided. *)
  fun sigexpStr se =
    case se of
        SigId nm => nm
      | SigSig _ => "sig ... end"
      | SigWhere (se, binds) =>
          sigexpStr se
          ^ String.concat
              (List.map (fn (tvs, nm, t) =>
                 " where type " ^ tv tvs ^ nm ^ " = " ^ PpAst.ppTy t) binds)

  fun strexpStr se =
    case se of
        StrId nm => nm
      | StrApp (f, arg) => f ^ " (" ^ strexpStr arg ^ ")"
      | StrStruct _ => "struct ... end"
      | StrLet _ => "let ... end"
      | StrConstraint (se, sg, opaque) => strexpStr se ^ ascriptionStr (sg, opaque)
  and ascriptionStr (sg, opaque) =
    (if opaque then " :> " else " : ") ^ sigexpStr sg

  (* What follows the name of a structure: its signature if it has one, or else
     the structure it is a copy or a functor's result of. *)
  fun strSuffix se =
    case se of
        StrConstraint (_, sg, opaque) => ascriptionStr (sg, opaque)
      | StrId _ => " = " ^ strexpStr se
      | StrApp _ => " = " ^ strexpStr se
      | _ => ""

  (* ---- doc-comments: a (** ... *) documents the token that comes next ---- *)

  fun normalizeWs s =
    let
      val toks = String.tokens Char.isSpace s
    in String.concatWith " " toks end

  (* The last doc-comment in src[i, stop), which holds only white space and
     (closed) comments, or "". Exactly two asterisks open a doc-comment: more of
     them make a banner. *)
  fun docIn src (i, stop) =
    let
      fun at (k, s) =
        k + 1 < stop andalso String.sub (src, k) = String.sub (s, 0)
        andalso String.sub (src, k + 1) = String.sub (s, 1)
      fun close (k, depth) =
        if depth = 0 orelse k >= stop then k
        else if at (k, "(*") then close (k + 2, depth + 1)
        else if at (k, "*)") then close (k + 2, depth - 1)
        else close (k + 1, depth)
      fun isDoc k =
        String.sub (src, k + 2) = #"*"
        andalso String.sub (src, k + 3) <> #"*"
        andalso String.sub (src, k + 3) <> #")"
      fun go (k, found) =
        if k >= stop then found
        else if at (k, "(*") then
          let val e = close (k + 2, 1)
          in
            go (e, if isDoc k
                   then normalizeWs (String.substring (src, k + 3, e - k - 5))
                   else found)
          end
        else go (k + 1, found)
    in go (i, "") end

  (* A parsed source. `docs span` is the documentation of each binding of the
     declaration at `span`: the doc-comment before its first token, then the one
     before each `and` that joins its bindings. *)
  type source = { prog : program, docs : span -> string list }

  fun parseSource src : source =
    let
      val ptoks = Lexer.tokenize src
      val prog = Parser.parse ptoks
      val toks = Vector.fromList ptoks
      val n = Vector.length toks
      fun lo i = #lo (#2 (Vector.sub (toks, i)))
      fun hi i = #hi (#2 (Vector.sub (toks, i)))

      val lines =
        let
          fun starts (i, acc) =
            if i >= String.size src then List.rev acc
            else starts (i + 1, if String.sub (src, i) = #"\n" then i + 1 :: acc else acc)
        in Vector.fromList (0 :: starts (0, [])) end
      fun offset ({line, col} : pos) = Vector.sub (lines, line) + col

      fun docBefore i =
        docIn src (if i = 0 then 0 else offset (hi (i - 1)), offset (lo i))

      fun before' (a : pos, b : pos) =
        #line a < #line b orelse (#line a = #line b andalso #col a < #col b)
      (* index of the first token in [a, b) that does not start before p *)
      fun find (p, a, b) =
        if a >= b then a
        else
          let val mid = (a + b) div 2
          in if before' (lo mid, p) then find (p, mid + 1, b) else find (p, a, mid) end

      fun docs ({lo = p, hi = q} : span) =
        let
          val first = find (p, 0, n)
          fun ands (i, depth) =
            if i >= n orelse not (before' (lo i, q)) then []
            else
              case #1 (Vector.sub (toks, i)) of
                  Token.LET => ands (i + 1, depth + 1)
                | Token.LOCAL => ands (i + 1, depth + 1)
                | Token.SIG => ands (i + 1, depth + 1)
                | Token.STRUCT => ands (i + 1, depth + 1)
                | Token.LPAREN => ands (i + 1, depth + 1)
                | Token.END => ands (i + 1, depth - 1)
                | Token.RPAREN => ands (i + 1, depth - 1)
                | Token.AND =>
                    if depth = 0 then docBefore i :: ands (i + 1, depth)
                    else ands (i + 1, depth)
                | _ => ands (i + 1, depth)
        in docBefore first :: ands (first, 0) end
    in { prog = prog, docs = docs } end

  (* ---- item extraction from the AST ---- *)

  (* f gives what one binding declares, as a function of its documentation. *)
  fun eachBinding f (binds, docs) =
    case (binds, docs) of
        ([], _) => []
      | (b :: bs, []) => f b "" @ eachBinding f (bs, [])
      | (b :: bs, d :: ds) => f b d @ eachBinding f (bs, ds)

  fun one (kind, name, detail) doc : item list =
    [ { kind = kind, name = name, detail = detail, doc = doc } ]

  fun typeItem kw (tvs, nm) = one ("type", nm, kw ^ " " ^ tv tvs ^ nm)
  fun typeDefItem (tvs, nm, t) =
    one ("type", nm, "type " ^ tv tvs ^ nm ^ " = " ^ PpAst.ppTy t)
  fun datatypeItem (db : datbind) = one ("datatype", #name db, datbindStr db)
  fun exceptionItem (c, tyo) = one ("exception", c, "exception " ^ conStr (c, tyo))

  (* The variables a pattern binds, each with its type if annotated. A lone
     identifier may also be a constructor without argument; those of the Basis
     are known not to be variables. *)
  fun boundVars p =
    case patNode p of
        PVar v =>
          if Char.contains v #"."
             orelse List.exists (fn c => c = v)
                      ["true", "false", "nil", "NONE", "LESS", "EQUAL", "GREATER"]
          then [] else [(v, NONE)]
      | PTyped (p, t) =>
          (case (patNode p, boundVars p) of
               (PVar _, [(v, _)]) => [(v, SOME t)]
             | (PAs _, (v, _) :: vs) => (v, SOME t) :: vs
             | (_, vs) => vs)
      | PAs (v, p) => (v, NONE) :: boundVars p
      | PTuple ps => List.concat (List.map boundVars ps)
      | PList ps => List.concat (List.map boundVars ps)
      | PRecord (fs, _) => List.concat (List.map (boundVars o #2) fs)
      | PCon (_, p) => boundVars p
      | PInfix (_, l, r) => boundVars l @ boundVars r
      | PWild => []
      | PLit _ => []

  (* Signatures by name, each with the `docs` of the source it is declared in. *)
  type sigenv = (ident * (sigexp * (span -> string list))) list

  (* The entry for nm, and the environment without it: looking up the names in a
     signature found this way must end, even in `signature S = S`. *)
  fun lookupSig (env : sigenv, nm) =
    case env of
        [] => NONE
      | (k, v) :: rest =>
          if k = nm then SOME (v, rest)
          else
            (case lookupSig (rest, nm) of
                 NONE => NONE
               | SOME (found, rest') => SOME (found, (k, v) :: rest'))

  fun itemsOfSpec docs sp =
    let fun each f binds = eachBinding f (binds, docs (specSpan sp))
    in
      case specNode sp of
          SpecVal binds =>
            each (fn (v, t) => one ("val", v, "val " ^ v ^ " : " ^ PpAst.ppTy t)) binds
        | SpecType binds => each (typeItem "type") binds
        | SpecEqtype binds => each (typeItem "eqtype") binds
        | SpecTypeDef binds => each typeDefItem binds
        | SpecDatatype dbs => each datatypeItem dbs
        | SpecException ebs => each exceptionItem ebs
        | SpecStructure binds =>
            each (fn (nm, se) =>
              one ("structure", nm, "structure " ^ nm ^ " : " ^ sigexpStr se)) binds
        | SpecInclude se =>
            each (fn se => one ("include", "include", "include " ^ sigexpStr se)) [se]
    end

  fun itemsOfDec docs d =
    let fun each f binds = eachBinding f (binds, docs (decSpan d))
    in
      case decNode d of
          DVal (_, binds, _) =>
            each (fn (p, _) => fn doc =>
              List.concat
                (List.map
                   (fn (v, tyo) =>
                     one ("val", v,
                          "val " ^ v ^ (case tyo of NONE => ""
                                                  | SOME t => " : " ^ PpAst.ppTy t))
                         doc)
                   (boundVars p))) binds
        | DFun (_, funs) =>
            each (fn (name, _) => one ("fun", name, "fun " ^ name)) funs
        | DType binds => each typeDefItem binds
        | DDatatype (dbs, _) => each datatypeItem dbs
        | DException ebs => each exceptionItem ebs
        | DStructure binds =>
            each (fn (nm, se) =>
              one ("structure", nm, "structure " ^ nm ^ strSuffix se)) binds
        | DSignature binds =>
            each (fn (nm, _) => one ("signature", nm, "signature " ^ nm)) binds
        | DLocal (_, ds) => List.concat (List.map (itemsOfDec docs) ds)
        | _ => []
    end

  (* NONE if the signature is a name that no input file declares *)
  fun itemsOfSigexp (env, docs) se =
    case se of
        SigSig sps => SOME (List.concat (List.map (itemsOfSpec docs) sps))
      | SigWhere (se, _) => itemsOfSigexp (env, docs) se
      | SigId nm =>
          (case lookupSig (env, nm) of
               NONE => NONE
             | SOME ((se, docs), env) => itemsOfSigexp (env, docs) se)

  (* An item of a signature that has no documentation there takes that of the
     declaration that implements it: the last one of its name in the body. *)
  fun documentedBy body (it : item) : item =
    let
      fun space kind =
        case kind of "fun" => "val" | "datatype" => "type" | _ => kind
      fun same (b : item) =
        #name b = #name it andalso space (#kind b) = space (#kind it)
    in
      if #doc it <> "" then it
      else
        case List.find same (List.rev body) of
            NONE => it
          | SOME b => { kind = #kind it, name = #name it, detail = #detail it,
                        doc = #doc b }
    end

  (* the members a signature lets through, or all of them if it is not known *)
  fun itemsOfSealed (env, docs) (se, sg) =
    case itemsOfSigexp (env, docs) sg of
        SOME items => List.map (documentedBy (itemsOfStrexp (env, docs) se)) items
      | NONE => itemsOfStrexp (env, docs) se

  and itemsOfStrexp (env, docs) se =
    case se of
        StrStruct ds => List.concat (List.map (itemsOfDec docs) ds)
      | StrConstraint (se, sg, _) => itemsOfSealed (env, docs) (se, sg)
      | StrLet (_, se) => itemsOfStrexp (env, docs) se
      | StrApp _ => []
      | StrId _ => []

  (* A module, and what its heading says after the name. *)
  type entry = modul * string

  fun entry (kind, name, suffix, items) doc : entry list =
    [ ({ kind = kind, name = name, doc = doc, items = items }, suffix) ]

  fun entriesOfDec (env, docs) d : entry list =
    let fun each f binds = eachBinding f (binds, docs (decSpan d))
    in
      case decNode d of
          DSignature binds =>
            each (fn (nm, se) =>
              entry ("signature", nm, case se of SigSig _ => "" | _ => " = " ^ sigexpStr se,
                     Option.getOpt (itemsOfSigexp (env, docs) se, []))) binds
        | DStructure binds =>
            each (fn (nm, se) =>
              entry ("structure", nm, strSuffix se, itemsOfStrexp (env, docs) se)) binds
        | DFunctor binds =>
            each (fn (fb : fctbind) =>
              let
                val arg = " (" ^ #arg fb ^ " : " ^ sigexpStr (#argSig fb) ^ ")"
                val (result, items) =
                  case #ascription fb of
                      NONE => ("", itemsOfStrexp (env, docs) (#body fb))
                    | SOME (opaque, sg) =>
                        (ascriptionStr (sg, opaque),
                         itemsOfSealed (env, docs) (#body fb, sg))
              in entry ("functor", #name fb, arg ^ result, items) end) binds
        | DLocal (_, ds) => List.concat (List.map (entriesOfDec (env, docs)) ds)
        | _ => []
    end

  (* the signatures declared at top level, the latest first *)
  fun sigsOf ({prog, docs} : source) : sigenv =
    let
      fun ofDec (d, acc) =
        case decNode d of
            DSignature binds =>
              List.foldl (fn ((nm, se), acc) => (nm, (se, docs)) :: acc) acc binds
          | DLocal (ds1, ds2) => List.foldl ofDec (List.foldl ofDec acc ds1) ds2
          | _ => acc
    in List.foldl ofDec [] prog end

  (* A name means the signature of the same file, if it has one by that name. *)
  fun entriesOfSources (sources : source list) : entry list =
    let
      val all = List.concat (List.map sigsOf sources)
    in
      List.concat
        (List.map
           (fn (source as {prog, docs}) =>
             List.concat
               (List.map (entriesOfDec (sigsOf source @ all, docs)) prog))
           sources)
    end

  fun modules src = List.map #1 (entriesOfSources [parseSource src])

  (* The entries of the files that parse, and the name and error of the rest. *)
  fun readFiles files =
    let
      fun go ([], sources, failed) = (entriesOfSources (List.rev sources), List.rev failed)
        | go ((name, src) :: rest, sources, failed) =
            let fun fail message = go (rest, sources, (name, message) :: failed)
            in
              case (SOME (parseSource src), "")
                   handle Lexer.Lex m => (NONE, m)
                        | Parser.Parse m => (NONE, m)
                        | Chr => (NONE, "bad character escape") of
                  (SOME source, _) => go (rest, source :: sources, failed)
                | (NONE, message) => fail message
            end
    in go (files, [], []) end

  fun modulesOfFiles files =
    let val (entries, failed) = readFiles files
    in { modules = List.map #1 entries, failed = failed } end

  (* ---- HTML rendering via sml-html ---- *)

  fun itemNode (it : item) =
    Html.el "li" []
      ([ Html.el "code" [] [Html.text (#detail it)] ]
       @ (if #doc it = "" then []
          else [ Html.text " - ",
                 Html.el "span" [("class", "doc")] [Html.text (#doc it)] ]))

  fun moduleNode ((m, suffix) : entry) =
    Html.el "section" []
      ([ Html.raw "\n",
         Html.el "h2" [] [Html.text (#kind m ^ " " ^ #name m ^ suffix)],
         Html.raw "\n" ]
       @ (if #doc m = "" then []
          else [ Html.el "p" [("class", "doc")] [Html.text (#doc m)],
                 Html.raw "\n" ])
       @ [ Html.el "ul" []
             (List.concat (List.map (fn it => [Html.raw "\n", itemNode it]) (#items m))
              @ [Html.raw "\n"]),
           Html.raw "\n" ])

  fun failedNodes [] = []
    | failedNodes failed =
        [ Html.el "section" []
            [ Html.raw "\n",
              Html.el "h2" [] [Html.text "Unparsed files"],
              Html.raw "\n",
              Html.el "ul" []
                (List.concat
                   (List.map
                      (fn (file, message) =>
                        [ Html.raw "\n",
                          Html.el "li" []
                            [ Html.el "code" [] [Html.text file],
                              Html.text (" - " ^ message) ] ])
                      failed)
                 @ [Html.raw "\n"]),
              Html.raw "\n" ],
          Html.raw "\n" ]

  fun htmlIndex (title, mods, failed) =
    Html.el "html" [("lang", "en")]
      [ Html.raw "\n",
        Html.el "head" []
          [ Html.raw "\n",
            Html.void "meta" [("charset", "utf-8")],
            Html.raw "\n",
            Html.el "title" [] [Html.text title],
            Html.raw "\n" ],
        Html.raw "\n",
        Html.el "body" []
          ([ Html.raw "\n",
             Html.el "h1" [] [Html.text title],
             Html.raw "\n" ]
           @ List.concat (List.map (fn m => [moduleNode m, Html.raw "\n"]) mods)
           @ failedNodes failed),
        Html.raw "\n" ]

  fun renderString {title, files} =
    let val (mods, failed) = readFiles files
    in Html.document (htmlIndex (title, mods, failed)) ^ "\n" end

  fun markdownString {title, files} =
    let
      val (mods, failed) = readFiles files
      fun itemMd (it : item) =
        "- `" ^ #detail it ^ "`"
        ^ (if #doc it = "" then "" else " - " ^ #doc it)
      fun modMd ((m, suffix) : entry) =
        "## " ^ #kind m ^ " " ^ #name m ^ suffix ^ "\n"
        ^ (if #doc m = "" then "" else "\n" ^ #doc m ^ "\n")
        ^ "\n" ^ String.concatWith "\n" (List.map itemMd (#items m)) ^ "\n"
      val failedMd =
        if List.null failed then []
        else [ "## Unparsed files\n\n"
               ^ String.concat
                   (List.map (fn (file, message) =>
                      "- `" ^ file ^ "` - " ^ message ^ "\n") failed) ]
    in "# " ^ title ^ "\n\n" ^ String.concatWith "\n" (List.map modMd mods @ failedMd) end

  (* ---- thin file-I/O shell ---- *)

  fun sortStrings xs =
    let
      fun insert (x, []) = [x]
        | insert (x, y :: ys) =
            if String.<= (x, y) then x :: y :: ys else y :: insert (x, ys)
    in List.foldr insert [] xs end

  fun readFile path =
    let
      val ins = TextIO.openIn path
      val s = TextIO.inputAll ins
      val () = TextIO.closeIn ins
    in s end

  (* The last arc of a directory's path, however it is written; "/" has none. *)
  fun dirTitle root =
    let val path = OS.Path.mkCanonical root
    in case OS.Path.file path of "" => path | name => name end

  fun render {root, out} =
    let
      val dir = OS.FileSys.openDir root
      fun readEntries acc =
        case OS.FileSys.readDir dir of
            SOME e => readEntries (e :: acc) | NONE => acc
      val entries = readEntries []
      val () = OS.FileSys.closeDir dir
      val srcs = sortStrings
        (List.filter (fn e =>
            String.isSuffix ".sig" e orelse String.isSuffix ".sml" e) entries)
      val files = List.map (fn e => (e, readFile (OS.Path.concat (root, e)))) srcs
      val html = renderString {title = dirTitle root, files = files}
      val outs = TextIO.openOut out
      val () = TextIO.output (outs, html)
      val () = TextIO.closeOut outs
    in () end
end
