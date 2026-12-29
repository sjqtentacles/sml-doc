(* doc.sig

   A documentation generator built on the sml-mlast frontend and the sml-html
   renderer. It parses .sig/.sml sources, extracts the documented items
   (signatures, structures, functors and their val/type/datatype/exception
   members) together with `(** ... *)` doc-comments, and emits a static HTML
   (or Markdown) index.

   A doc-comment starts with exactly two asterisks and documents the declaration,
   specification or `and` binding that is the next thing after it; one that
   stands before anything else is ignored. A structure or functor with a result
   signature lists the members of that signature, looked up by name among all the
   inputs; one without a doc-comment there takes that of its declaration in the
   body. If no input declares the signature, the members of the body are listed
   instead.

   The pure core (`modules`, `modulesOfFiles`, `renderString`, `markdownString`)
   is deterministic and golden-tested; `render` is the thin file-I/O shell. *)

signature DOC =
sig
  (* A documented member of a module. `detail` is the rendered signature-ish
     line; `doc` is the associated (** ... *) text, or "" if none. *)
  type item = { kind : string, name : string, detail : string, doc : string }

  (* A top-level signature / structure / functor and its members. *)
  type modul = { kind : string, name : string, doc : string, items : item list }

  (* Extract the modules documented in a single source string. Source that the
     sml-mlast frontend does not accept raises its `Lexer.Lex` or `Parser.Parse`,
     or `Chr` for a character escape out of range. *)
  val modules : string -> modul list

  (* The same for a set of (filename, source) inputs, in order. An input that
     does not parse is left out and listed in `failed` as (filename, error). *)
  val modulesOfFiles : (string * string) list
                       -> { modules : modul list, failed : (string * string) list }

  (* Pure HTML index page for a set of (filename, source) inputs. Those that do
     not parse are named in a closing "Unparsed files" section. *)
  val renderString   : { title : string, files : (string * string) list } -> string

  (* Pure Markdown index for the same inputs. *)
  val markdownString : { title : string, files : (string * string) list } -> string

  (* Scan directory `root` for .sig/.sml files and write an HTML index to the
     file `out`. Thin I/O shell over `renderString`. *)
  val render : { root : string, out : string } -> unit
end
