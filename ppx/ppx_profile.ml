open Ppxlib
open Ast_builder.Default

let rec wrap_body ~loc ~name expr =
  match expr.pexp_desc with
  | Pexp_function (params, constraint_, Pfunction_body body) ->
    { expr with
      pexp_desc =
        Pexp_function
          (params, constraint_, Pfunction_body (wrap_body ~loc ~name body))
    }
  | _ ->
    (* Innermost body reached. [%expr ...] is a metaquot quotation. The body
       is captured as a thunk so [Babel_bench_runtime.bench] owns its
       execution and can run it in batches (or plainly, on recursive calls). *)
    [%expr
      Babel_bench_runtime.bench
        ~file:[%e estring ~loc loc.loc_start.pos_fname]
        ~line:[%e eint ~loc loc.loc_start.pos_lnum]
        ~function_name:[%e estring ~loc name]
        (fun () -> [%e expr])]
;;

let expand ~ctxt item =
  let loc = Expansion_context.Extension.extension_point_loc ctxt in
  (* Location.print_loc Format.std_formatter loc; *)
  match item.pstr_desc with
  | Pstr_value (rec_flag, bindings) ->
    (* (a list because of `let a = .. and b = ..`) *)
    let bindings =
      List.map
        (fun binding ->
          let name =
            (* binding.pvb_pat is the left side of the `=`. Only extract a
               label when it is a simple variable. *)
            match binding.pvb_pat.ppat_desc with
            | Ppat_var { txt = name; _ } -> name
            | _ -> "<pattern>"
          in
          (* Rewrite only the right side (pvb_expr) *)
          { binding with pvb_expr = wrap_body ~loc ~name binding.pvb_expr })
        bindings
    in
    { item with pstr_desc = Pstr_value (rec_flag, bindings) }
  | _ ->
    (* Not a `let` *)
    pstr_extension
      ~loc
      (Location.error_extensionf
         ~loc
         "%%profile must be attached to a let binding")
      []
;;

let extension =
  Extension.V3.declare
    "profile"
    Extension.Context.structure_item
    Ast_pattern.(pstr (__ ^:: nil))
    expand
;;

(* Executed once when the ppx driver starts *)
(* ——— Record-construction counting ———

   A second, whole-file pass: every record literal gets a
   [Babel_bench_runtime.Type_counts.incr ~site:"file:line:col"] bumped just
   before it. The site string is the only thing recorded — a ppx runs before
   the type checker, so the literal has no type yet and none is guessed here.
   The type_table/ tool later reads the compiler's .cmt output (the
   typedtree, written after checking) and resolves each site to its record
   type and word size; the two meet at trace-export time.

   Registered as an [impl] transformation, which ppxlib runs after the
   context-free pass above — so records inside [%profile]-wrapped bodies are
   seen too, carrying their original locations. *)

(* Syntactically-constant literals are still counted, but through
   {!Babel_bench_runtime.Type_counts.incr_constant}, which tags the site: for an
   IMMUTABLE record type the compiler lifts such a literal to static
   data — `{ x = 1; y = 2 }` allocates nothing at run time, even rebuilt
   in a loop (verified empirically on this toolchain) — so the export
   drops the tagged site once the type table confirms the type has no
   mutable field. The confirmation cannot happen here: mutability lives
   in the type declaration, which a ppx never sees, and a mutable-field
   record (`{ contents = 0 }`, any `{ count = 0 }` factory) allocates
   fresh on every evaluation no matter how constant it looks. Counting
   everything and deciding at the join keeps that case visible.

   Nested record literals are deliberately NOT constants here: each gets
   its own count, and blessing `{ a = { mutable_bit = 0 }; b = 1 }` as
   constant would hide the fresh inner block a mutable field forces.
   Anything not clearly constant stays untagged, so the error of this
   approximation is only ever an overcount (a counted-and-kept site the
   optimizer lifted anyway), never a miss. *)
let rec is_constant expr =
  match expr.pexp_desc with
  | Pexp_constant _ -> true
  | Pexp_construct (_, None) -> true
  | Pexp_construct (_, Some arg) -> is_constant arg
  | Pexp_variant (_, None) -> true
  | Pexp_variant (_, Some arg) -> is_constant arg
  | Pexp_tuple components ->
    (* components are labeled on this compiler: (label option, expr) *)
    List.for_all (fun (_, component) -> is_constant component) components
  | _ -> false
;;

let is_constant_record fields base =
  match base with
  | Some _ -> false (* a with-update copies the whole record afresh *)
  | None ->
    List.for_all (fun (_, field_expr) -> is_constant field_expr) fields
;;

(* [site_loc] is the record literal's own location — the same position the
   typedtree will carry for its [Texp_record] node, which is what makes the
   join key line up. The generated code is marked ghost so tools know it was
   never in the source. *)
let count_before ~constant ~site_loc expr =
  let loc = { site_loc with loc_ghost = true } in
  let site =
    Printf.sprintf
      "%s:%d:%d"
      site_loc.loc_start.pos_fname
      site_loc.loc_start.pos_lnum
      (site_loc.loc_start.pos_cnum - site_loc.loc_start.pos_bol)
  in
  if constant
  then
    [%expr
      Babel_bench_runtime.Type_counts.incr_constant
        ~site:[%e estring ~loc site];
      [%e expr]]
  else
    [%expr
      Babel_bench_runtime.Type_counts.incr ~site:[%e estring ~loc site];
      [%e expr]]
;;

let instrument_records =
  object (self)
    inherit Ast_traverse.map as super

    (* Recurse into a record literal's parts without wrapping the literal
       itself — for the positions where the literal must stay syntactically
       an allocation. *)
    method private record_parts fields base =
      ( List.map
          (fun (label, field_expr) -> label, self#expression field_expr)
          fields
      , Option.map self#expression base )

    method! expression expr =
      match expr.pexp_desc with
      (* `stack_ e` requires [e] to remain syntactically an allocation — a
         sequence in its place is a compile error — and a stack block never
         reaches the heap books this report is compared against, so stack
         records are not counted at all: skipping is the accurate answer, not
         a concession. Fields still recurse, for heap literals nested inside.
         (The optimizer also stack-allocates some UNMARKED non-escaping
         records on this toolchain; those sites are invisible to syntax and
         stay counted — one reason a shelf's rows may exceed its books.) *)
      | Pexp_stack ({ pexp_desc = Pexp_record (fields, base); _ } as record)
        ->
        let fields, base = self#record_parts fields base in
        let record =
          { record with pexp_desc = Pexp_record (fields, base) }
        in
        { expr with pexp_desc = Pexp_stack record }
      | Pexp_stack
          ({ pexp_desc =
               Pexp_construct
                 ( lid
                 , Some
                     ({ pexp_desc = Pexp_record (fields, base); _ } as record)
                 )
           ; _
           } as inner) ->
        let fields, base = self#record_parts fields base in
        let record =
          { record with pexp_desc = Pexp_record (fields, base) }
        in
        let inner =
          { inner with pexp_desc = Pexp_construct (lid, Some record) }
        in
        { expr with pexp_desc = Pexp_stack inner }
      (* A record literal directly under a constructor is wrapped from the
         OUTSIDE: `A [{ x }]` may be an inline record (`A of [{ x : int }]`),
         whose argument must stay syntactically a literal — `A (incr;
         [{ x }])` would be rejected by the type checker. Wrapping the
         construct keeps both readings legal, and the count is still one
         block either way (an inline record IS the constructor block). The
         site key stays the record literal's own location, since that is the
         position the typedtree resolves. *)
      | Pexp_construct
          ( lid
          , Some ({ pexp_desc = Pexp_record (fields, base); _ } as record) )
        when not record.pexp_loc.loc_ghost ->
        let constant = is_constant_record fields base in
        let fields, base = self#record_parts fields base in
        let record =
          { record with pexp_desc = Pexp_record (fields, base) }
        in
        count_before
          ~constant
          ~site_loc:record.pexp_loc
          { expr with pexp_desc = Pexp_construct (lid, Some record) }
      | Pexp_record (fields, base) when not expr.pexp_loc.loc_ghost ->
        (* children first, so a nested literal gets its own count *)
        count_before
          ~constant:(is_constant_record fields base)
          ~site_loc:expr.pexp_loc
          (super#expression expr)
      | _ -> super#expression expr
  end
;;

(* Executed once when the ppx driver starts *)
let () =
  Driver.register_transformation
    ~rules:[ Context_free.Rule.extension extension ]
    ~impl:instrument_records#structure
    "ppx_profile"
;;
