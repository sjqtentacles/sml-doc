(* test.sml - sml-doc golden HTML/Markdown index for a fixture package.

   The RED vector set: the generated HTML index for a small fixture package
   equals a fixed golden string (byte-identical on both compilers). We also
   assert doc-comment extraction and item structure. *)

structure Tests =
struct
  open Harness

  val fixtureSig =
    String.concatWith "\n"
      [ "(** A total order over values of type t. *)"
      , "signature ORD ="
      , "sig"
      , "  (** the ordered element type *)"
      , "  type t"
      , "  (** compare two elements *)"
      , "  val compare : t * t -> order"
      , "end" ]

  val fixtureSml =
    String.concatWith "\n"
      [ "(** Binary search trees over an ordered key. *)"
      , "structure Tree ="
      , "struct"
      , "  (** the tree type *)"
      , "  datatype 'a t = Leaf | Node of 'a t * 'a * 'a t"
      , "  (** the empty tree *)"
      , "  val empty = Leaf"
      , "  (** insert a key *)"
      , "  fun insert x t = t"
      , "end" ]

  val files = [("ord.sig", fixtureSig), ("tree.sml", fixtureSml)]

  val goldenHtml =
    "<!DOCTYPE html>\n\
    \<html lang=\"en\">\n\
    \<head>\n\
    \<meta charset=\"utf-8\">\n\
    \<title>demo</title>\n\
    \</head>\n\
    \<body>\n\
    \<h1>demo</h1>\n\
    \<section>\n\
    \<h2>signature ORD</h2>\n\
    \<p class=\"doc\">A total order over values of type t.</p>\n\
    \<ul>\n\
    \<li><code>type t</code> - <span class=\"doc\">the ordered element type</span></li>\n\
    \<li><code>val compare : t * t -&gt; order</code> - <span class=\"doc\">compare two elements</span></li>\n\
    \</ul>\n\
    \</section>\n\
    \<section>\n\
    \<h2>structure Tree</h2>\n\
    \<p class=\"doc\">Binary search trees over an ordered key.</p>\n\
    \<ul>\n\
    \<li><code>datatype &#x27;a t = Leaf | Node of &#x27;a t * &#x27;a * &#x27;a t</code> - <span class=\"doc\">the tree type</span></li>\n\
    \<li><code>val empty</code> - <span class=\"doc\">the empty tree</span></li>\n\
    \<li><code>fun insert</code> - <span class=\"doc\">insert a key</span></li>\n\
    \</ul>\n\
    \</section>\n\
    \</body>\n\
    \</html>\n"

  (* What Doc.modules finds, one line a module: details, docs in braces. *)
  fun braces "" = ""
    | braces doc = " {" ^ doc ^ "}"
  fun showItem (it : Doc.item) = #detail it ^ braces (#doc it)
  fun showModule (m : Doc.modul) =
    #kind m ^ " " ^ #name m ^ braces (#doc m)
    ^ " [" ^ String.concatWith "; " (List.map showItem (#items m)) ^ "]"
  fun showAll mods = String.concatWith " | " (List.map showModule mods)
  fun checkSrc name (expected, src) =
    checkString name (expected, showAll (Doc.modules src))

  fun runComments () =
    let
      val () = section "doc-comments attach by position"
      val () = checkSrc "same member name in two signatures"
        ("signature A [type t {doc A.t}] | signature B [type t {doc B.t}]",
         "signature A = sig (** doc A.t *) type t end\n\
         \signature B = sig (** doc B.t *) type t end")
      val () = checkSrc "undocumented member stays undocumented"
        ("signature A [type t {doc A.t}] | signature B [type t]",
         "signature A = sig (** doc A.t *) type t end signature B = sig type t end")
      val () = checkSrc "and bindings"
        ("structure S [fun f {f}; fun g {g}; val h]",
         "structure S = struct (** f *) fun f x = 1 (** g *) and g x = 2 val h = 3 end")
      val () = checkSrc "and inside a binding is not counted"
        ("structure S [fun f {f}; fun g {g}]",
         "structure S = struct (** f *) fun f x = let val a = 1 (** no *) and b = 2 in a end\n\
         \(** g *) and g x = 2 end")
      val () = checkSrc "and between modules"
        ("structure S {s} [val x {x}; val y {y}] | structure T {t} [val z]",
         "(** s *) structure S = struct (** x *) val x = 1 (** y *) and y = 2 end\n\
         \(** t *) and T = struct val z = 3 end")
      val () = checkSrc "include"
        ("signature B [include ORD {inherits}; val x : int]",
         "signature B = sig (** inherits *) include ORD val x : int end")
      val () = checkSrc "before open, local and end"
        ("structure S [val a; val b; val c]",
         "structure S = struct (** o *) open L val a = 1\n\
         \(** l *) local val h = 1 in val b = 2 (** e *) end val c = 3 end")
      val () = checkSrc "symbolic names, op, rec, pattern"
        ("structure S [val @ {app}; val loop {loops}; val p {pair}; val q {pair}]",
         "structure S = struct (** app *) val op @ = f (** loops *) val rec loop = fn x => x\n\
         \(** pair *) val (p, q) = (1, 2) end")
      val () = checkSrc "symbolic name in a signature"
        ("signature A [val ++ : int * int -> int {concat}]",
         "signature A = sig (** concat *) val ++ : int * int -> int end")
      val () = checkSrc "last doc-comment wins, plain ones are skipped"
        ("structure S [val x {two}]",
         "structure S = struct (** one *) (** two *) (* note *) val x = 1 end")
      val () = checkSrc "banner, plain and empty comments"
        ("structure S [val x; val y; val z; val w]",
         "structure S = struct (**** helpers ****) val x = 1 (*** b *) val y = 2\n\
         \(* p *) val z = 3 (**) val w = 4 end")
      val () = checkSrc "nested comment, no space after the asterisks"
        ("structure S [val x {a (* b *) c}; val y {d}]",
         "structure S = struct (** a (* b *) c *) val x = 1 (**d*) val y = 2 end")
      val () = checkSrc "comment signs in a string"
        ("structure S [val x; val y {why}]",
         "structure S = struct val x = \"(** no\\\n   \\\" (** why *) val y = 2 end")
    in () end

  fun runMembers () =
    let
      val () = section "members"
      val () = checkSrc "structure sealed with a named signature"
        ("signature SIG [val x : int {the x}] | structure S [val x : int {the x}]",
         "signature SIG = sig (** the x *) val x : int end\n\
         \structure S :> SIG = struct val x = 1 val hidden = 2 end")
      val () = checkSrc "named signature under where type"
        ("signature SIG [type t] | structure S [type t]",
         "signature SIG = sig type t end\n\
         \structure S : SIG where type t = int = struct type t = int val h = 2 end")
      val () = checkSrc "comments in the body serve an undocumented signature"
        ("structure S [val a : int {two}; type t {t}; val f : int {spec}; exception a; val b : int]",
         "structure S :> sig val a : int type t (** spec *) val f : int exception a val b : int end =\n\
         \struct (** one *) val a = 0 (** two *) fun a x = x (** t *) datatype t = T\n\
         \(** body *) val f = 1 exception a val b = 2 end")
      val () = checkSrc "the same through a signature's name"
        ("signature SIG [val x : int] | structure S [val x : int {impl}]",
         "signature SIG = sig val x : int end structure S :> SIG = struct (** impl *) val x = 1 end")
      val () = checkSrc "the same in a functor"
        ("functor F [val a : int {impl}]",
         "functor F (X : ORD) : sig val a : int end = struct (** impl *) val a = 1 end")
      val () = checkSrc "unknown signature: members of the body"
        ("structure S [val x]", "structure S :> SIG = struct val x = 1 end")
      val () = checkSrc "signature that names another"
        ("signature A [val a : int] | signature B [val a : int]",
         "signature A = sig val a : int end signature B = A")
      val () = checkSrc "signature that names itself" ("signature A []", "signature A = A")
      val () = checkSrc "signature redefined from the earlier one"
        ("signature A [val a : int] | signature A [val a : int]",
         "signature A = sig val a : int end signature A = A")
      val () = checkSrc "annotated and compound val patterns"
        ("structure S [val x : int; val a; val b; val h; val t; val r; val all; val one]",
         "structure S = struct val x : int = 1 val (a, b) = (1, 2) val h :: t = l\n\
         \val {f = r, ...} = q val all as (one, NONE) = p val () = () val _ = 3 end")
      val () = checkSrc "local in a structure"
        ("structure S [val pub]",
         "structure S = struct local val h = 1 in val pub = 2 end end")
      val () = checkSrc "local at top level"
        ("structure S [val x]",
         "local structure H = struct end in structure S = struct val x = 1 end end")
      val () = checkSrc "sealed functor"
        ("functor F [val a : int]",
         "functor F (X : ORD) :> sig val a : int end = struct val a = 1 val hidden = 2 end")
      val () = checkSrc "unsealed functor"
        ("functor F [val a]", "functor F (X : ORD) = struct val a = 1 end")
      val () = checkSrc "structure and include details"
        ("signature B [include ORD where type t = int; structure X : SIG]"
         ^ " | structure T [structure L = List; structure M = F (X); structure N : SIG; structure P]",
         "signature B = sig include ORD where type t = int structure X : SIG end\n\
         \structure T = struct structure L = List structure M = F (X)\n\
         \structure N : SIG = List structure P = struct end end")
    in () end

  fun runFiles () =
    let
      val () = section "several files"
      val sealed = ("a.sml", "structure S :> SIG = struct val x = 1 val h = 2 end")
      val sigFile = ("sig.sig", "signature SIG = sig (** the x *) val x : int end")
      val bad = ("bad.sml", "abstype t = T with end")
      val unclosed = ("open.sml", "(* no end")
      val {modules, failed} = Doc.modulesOfFiles [sealed, bad, sigFile, unclosed]
      val () = checkString "signature found in another file"
        ("structure S [val x : int {the x}] | signature SIG [val x : int {the x}]",
         showAll modules)
      val () = checkStringList "files that do not parse"
        (["bad.sml", "open.sml"], List.map #1 failed)
      val () = check "with a reason" (List.all (fn (_, m) => m <> "") failed)
      val () = checkStringList "character escape out of range: the lexer's reason"
        (["c.sml: character code above 255"],
         List.map (fn (n, m) => n ^ ": " ^ m)
           (#failed (Doc.modulesOfFiles [("c.sml", "val s = \"\\999\"")])))
      val () = checkRaises "modules still raises" (fn () => Doc.modules (#2 bad))

      val html = Doc.renderString {title = "t", files = [bad, sealed]}
      val () = check "html keeps the good file"
        (String.isSubstring "<h2>structure S :&gt; SIG</h2>" html)
      val () = check "html names the bad file"
        (String.isSubstring "<h2>Unparsed files</h2>" html
         andalso String.isSubstring "<li><code>bad.sml</code> - " html)
      val md = Doc.markdownString {title = "t", files = [bad, sealed]}
      val () = check "markdown keeps the good file"
        (String.isSubstring "## structure S :> SIG\n" md)
      val () = check "markdown names the bad file"
        (String.isSubstring "## Unparsed files\n\n- `bad.sml` - " md)
      fun heading src = Doc.markdownString {title = "t", files = [("f", src)]}
      val () = check "functor heading"
        (String.isSubstring "## functor F (X : ORD) :> SIG\n"
           (heading "functor F (X : ORD) :> SIG = struct end"))
      val () = check "structure alias heading"
        (String.isSubstring "## structure L = List\n" (heading "structure L = List"))

      val () = section "render"
      (* a fresh directory: tmpName makes a file of a name not in use *)
      val dir = OS.FileSys.tmpName ()
      val () = OS.FileSys.remove dir handle OS.SysErr _ => ()
      val () = OS.FileSys.mkDir dir
      val src = OS.Path.concat (dir, "a.sml")
      val out = OS.Path.concat (dir, "o.html")
      fun write (path, s) =
        let val f = TextIO.openOut path
        in TextIO.output (f, s); TextIO.closeOut f end
      fun page root =
        let
          val () = Doc.render {root = root, out = out}
          val f = TextIO.openIn out
        in TextIO.inputAll f before TextIO.closeIn f end
      val () = write (src, "structure S = struct val x = 1 end")
      val title = "<title>" ^ OS.Path.file dir ^ "</title>"
      val plain = page dir
      val () = check "directory name is the title" (String.isSubstring title plain)
      val () = check "source is documented" (String.isSubstring "<h2>structure S</h2>" plain)
      val () = check "same page with a trailing separator" (page (dir ^ "/") = plain)
      val () = List.app OS.FileSys.remove [src, out]
      val () = OS.FileSys.rmDir dir
    in () end

  fun runAll () =
    let
      val () = section "module / item extraction"
      val mods = Doc.modules fixtureSig
      val () = checkInt "one module in ord.sig" (1, List.length mods)
      val ord = hd mods
      val () = checkString "module name" ("ORD", #name ord)
      val () = checkString "module kind" ("signature", #kind ord)
      val () = checkString "module doc"
                 ("A total order over values of type t.", #doc ord)
      val () = checkInt "two items" (2, List.length (#items ord))
      val () = checkString "first item doc"
                 ("the ordered element type", #doc (hd (#items ord)))

      val () = section "golden HTML index"
      val got = Doc.renderString {title = "demo", files = files}
      val () =
        if got = goldenHtml then check "html index matches golden" true
        else (print ("    --- got ---\n" ^ got ^ "\n    --- want ---\n"
                     ^ goldenHtml ^ "\n");
              check "html index matches golden" false)

      val () = section "markdown index"
      val md = Doc.markdownString {title = "demo", files = files}
      val () = check "markdown has module heading"
                 (String.isSubstring "## signature ORD" md)
      val () = check "markdown has item"
                 (String.isSubstring "`val compare : t * t -> order`" md)
    in runComments (); runMembers (); runFiles () end

  fun run () = (reset (); runAll (); Harness.run ())
end
