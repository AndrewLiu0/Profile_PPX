(** PPX rewriter providing the [%profile] extension.

    This library is a PPX: it runs during compilation, not at runtime.

    Example transformation:
    {[
      let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)
    ]}
    ->
    {[
      let rec fib n =
        Runtime.bench
          ~file:"demo/demo.ml"
          ~line:1
          ~function_name:"fib"
          (fun () -> if n < 2 then n else fib (n - 1) + fib (n - 2))
      ;;
    ]}

    The outermost call benchmarks the thunk in growing batches and prints
    ns/run; recursive calls (made while that measurement is running) run the
    thunk plainly.

    A second, whole-file pass counts record constructions: every
    non-constant record literal [e] becomes
    [(Runtime.Type_counts.incr ~site:"file:line:col"; e)]. The site is
    position only — a ppx runs before the type checker, so the literal
    has no type yet; the [type_table/] tool resolves sites to types from
    the compiler's [.cmt] files afterwards. Constant literals are skipped
    because the compiler allocates them statically, and a literal sitting
    directly under a constructor is wrapped from outside the constructor,
    because an inline-record argument must stay syntactically a literal. *)

open Ppxlib

(** [wrap_body ~loc ~name expr] rewrites a function's right-hand side so the
    innermost body is timed. This funtionality will change over time. *)
val wrap_body : loc:location -> name:string -> expression -> expression

(* The handler ppxlib calls for each `%profile` node it finds.
   - [~ctxt] is supplied by ppxlib: metadata
   - [item] is the captured payload: the plain `let ...` structure item We
     must return the structure item that replaces the extension node. *)
val expand
  :  ctxt:Expansion_context.Extension.t
  -> structure_item
  -> structure_item

(* Describe the extension (nothing runs yet) *)
val extension : Extension.t
