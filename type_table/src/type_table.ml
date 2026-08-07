(* See the .mli for the architecture. Plain OCaml (no Core, no ppx), like the
   runtime library: this tool leans only on compiler-libs and yojson. *)

(* ——— name helpers (pure, tested in ../test) ——— *)

(* Split on the two-character "__" separator; "a__b__c" -> [a; b; c]. A lone
   '_' is an ordinary character - "sample_structure" stays whole - which is
   exactly why this cannot be a String.rindex hunt. *)
let split_on_double_underscore s =
  let n = String.length s in
  let rec go start i acc =
    if i + 1 >= n
    then List.rev (String.sub s start (n - start) :: acc)
    else if Char.equal s.[i] '_' && Char.equal s.[i + 1] '_'
    then go (i + 2) (i + 2) (String.sub s start (i - start) :: acc)
    else go start (i + 1) acc
  in
  if n = 0 then [] else go 0 0 []
;;

let display_unit_name base =
  let segments =
    split_on_double_underscore base
    |> List.filter (fun segment -> String.length segment > 0)
  in
  let segments =
    (* dune's executable wrapper is namespacing noise; a library's wrapper
       module ("runtime__") is a real module and stays *)
    match segments with
    | "dune" :: "exe" :: (_ :: _ as rest) -> rest
    | segments -> segments
  in
  match segments with
  | [] -> String.capitalize_ascii base
  | segments -> String.concat "." (List.map String.capitalize_ascii segments)
;;

let normalize_path_name name =
  let head, dotted_rest =
    match String.index_opt name '.' with
    | None -> name, ""
    | Some i ->
      String.sub name 0 i, String.sub name i (String.length name - i)
  in
  match String.equal head "Dune__exe", split_on_double_underscore head with
  | true, _ when String.length dotted_rest > 0 ->
    (* "Dune__exe.A.point" -> "A.point", matching unit A's own rows *)
    String.sub dotted_rest 1 (String.length dotted_rest - 1)
  | false, _ :: _ :: _ ->
    (* a mangled head like "Runtime__Sample_structure" -> dotted form *)
    display_unit_name head ^ dotted_rest
  | _, _ -> name
;;

(* ——— what one construction is worth ——— *)

let words_of_representation
  ~fields
  (representation : Types.record_representation)
  =
  match representation with
  | Record_unboxed -> 0
  | Record_inlined (_, _, Variant_unboxed) ->
    (* [@@unboxed] single-constructor variant: the constructor is erased, the
       "block" is the bare field - nothing is allocated *)
    0
  (* Deliberate wildcard on a variant: [record_representation] belongs to
     compiler-libs and gains/renames constructors between +ox snapshots (CI's
     switch and the dev boxes resolve the same "5.2.0+ox" to different
     revisions). Every representation that isn't one of the two unboxed cases
     above is a block that costs its fields, so the wildcard is the portable
     spelling of "boxed". *)
  | _ -> fields
;;

let loc_key (loc : Location.t) =
  Printf.sprintf
    "%s:%d:%d"
    loc.loc_start.pos_fname
    loc.loc_start.pos_lnum
    (loc.loc_start.pos_cnum - loc.loc_start.pos_bol)
;;

let is_immutable_label_declaration (ld : Typedtree.label_declaration) =
  match ld.ld_mutable with Immutable -> true | Mutable _ -> false
;;

(* ——— pass 1: record declarations, keyed by first label's location ——— *)

module Declaration = struct
  type t =
    { display_name : string (* "Demo.M1.s", module path from the unit root *)
    ; immutable : bool
    }
end

(* The declaration walk tracks the module path itself instead of using
   [Tast_iterator], because the path is the point: a type declared in
   [module M1] must display as "Unit.M1.s" no matter which scope later
   constructs it. Functors and constrained modules are walked through;
   [include]d structures are not descended into (their declarations fall back
   to access-path naming - a residual wart, not a crash). *)
let declarations_of_structure
  ~unit_name
  ~(register : key:string -> Declaration.t -> unit)
  (structure : Typedtree.structure)
  =
  let qualified prefix name =
    String.concat "." (unit_name :: List.rev (name :: prefix))
  in
  let register_labels
    prefix
    ~type_name
    (labels : Typedtree.label_declaration list)
    =
    match labels with
    | [] -> ()
    | first :: _ ->
      register
        ~key:(loc_key first.ld_loc)
        { Declaration.display_name = qualified prefix type_name
        ; immutable = List.for_all is_immutable_label_declaration labels
        }
  in
  let declaration prefix (d : Typedtree.type_declaration) =
    match d.typ_kind with
    | Ttype_record labels ->
      register_labels prefix ~type_name:d.typ_name.txt labels
    | Ttype_variant constructors ->
      (* inline records: one pseudo-declaration per constructor, displayed
         "type.Constructor" *)
      List.iter
        (fun (c : Typedtree.constructor_declaration) ->
          match c.cd_args with
          | Cstr_record labels ->
            register_labels
              prefix
              ~type_name:(d.typ_name.txt ^ "." ^ c.cd_name.txt)
              labels
          | Cstr_tuple _ -> ())
        constructors
    | Ttype_record_unboxed_product _ | Ttype_abstract | Ttype_open -> ()
  in
  let rec structure_item prefix (item : Typedtree.structure_item) =
    match item.str_desc with
    | Tstr_type (_, declarations) ->
      List.iter (declaration prefix) declarations
    | Tstr_module binding -> module_binding prefix binding
    | Tstr_recmodule bindings -> List.iter (module_binding prefix) bindings
    | _ -> ()
  and module_binding prefix (binding : Typedtree.module_binding) =
    let name =
      match binding.mb_name.txt with Some name -> name | None -> "_"
    in
    module_expr (name :: prefix) binding.mb_expr
  and module_expr prefix (me : Typedtree.module_expr) =
    match me.mod_desc with
    | Tmod_structure str -> List.iter (structure_item prefix) str.str_items
    | Tmod_constraint (me, _, _, _) -> module_expr prefix me
    | Tmod_functor (_, me) -> module_expr prefix me
    | Tmod_ident _ | Tmod_apply _ | Tmod_apply_unit _ | Tmod_unpack _ -> ()
  in
  List.iter (structure_item []) structure.str_items
;;

(* ——— pass 2: constructions, resolved to declarations at the end ——— *)

module Construction = struct
  type t =
    { site : string
    ; declaration_key : string (* first label's declaration location *)
    ; fallback_name : string (* when no scanned cmt declares the type *)
    ; words : int
    ; fallback_immutable : bool (* from the labels at the construction *)
    }
end

(* The fallback name, for types declared outside the scanned tree: the
   checker's access path, unit-qualified when the path is local (its head
   identifier is not a compilation unit), normalized when global. *)
let fallback_name ~unit_name (label : Types.label_description) =
  match Types.get_desc label.lbl_res with
  | Tconstr (path, _, _) ->
    (match Ident.is_global (Path.head path) with
     | true -> normalize_path_name (Path.name path)
     | false -> unit_name ^ "." ^ Path.name path)
  | _ -> unit_name ^ ".<unknown>"
;;

let constructions_of_structure
  ~unit_name
  ~(record : Construction.t -> unit)
  (structure : Typedtree.structure)
  =
  let expr (iterator : Tast_iterator.iterator) (e : Typedtree.expression) =
    (match e.exp_desc with
     | Texp_record { fields; representation; _ }
       when (not e.exp_loc.loc_ghost) && Array.length fields > 0 ->
       let label, _ = fields.(0) in
       let immutable =
         Array.for_all
           (fun ((l : Types.label_description), _) ->
             match l.lbl_mut with Immutable -> true | Mutable _ -> false)
           fields
       in
       record
         { Construction.site = loc_key e.exp_loc
         ; declaration_key = loc_key label.lbl_loc
         ; fallback_name = fallback_name ~unit_name label
         ; words =
             words_of_representation
               ~fields:(Array.length fields)
               representation
         ; fallback_immutable = immutable
         }
     | _ -> ());
    Tast_iterator.default_iterator.expr iterator e
  in
  let iterator = { Tast_iterator.default_iterator with expr } in
  iterator.structure iterator structure
;;

(* ——— filesystem sweep ——— *)

(* [Sys_error] mid-walk (dangling symlink, entry deleted underfoot) is a
   skip, not a crash - same contract as an unreadable .cmt below. *)
let rec cmt_files_under path =
  match Sys.is_directory path with
  | true ->
    Sys.readdir path
    |> Array.to_list
    |> List.concat_map (fun entry ->
      cmt_files_under (Filename.concat path entry))
  | false -> if Filename.check_suffix path ".cmt" then [ path ] else []
  | exception Sys_error message ->
    Printf.eprintf "[type_table] skipping %s\n%!" message;
    []
;;

module Site = struct
  type t =
    { site : string
    ; type_name : string
    ; words : int
    ; immutable : bool
    }
end

let table_of_roots roots =
  let declarations : (string, Declaration.t) Hashtbl.t = Hashtbl.create 97 in
  let constructions : (string, Construction.t) Hashtbl.t =
    Hashtbl.create 97
  in
  let read_cmt cmt_path =
    let unit_name =
      display_unit_name
        (Filename.remove_extension (Filename.basename cmt_path))
    in
    match (Cmt_format.read_cmt cmt_path).cmt_annots with
    | Implementation structure ->
      declarations_of_structure
        ~unit_name
        ~register:(fun ~key declaration ->
          match Hashtbl.mem declarations key with
          | true -> ()
          | false -> Hashtbl.add declarations key declaration)
        structure;
      constructions_of_structure
        ~unit_name
        ~record:(fun construction ->
          match Hashtbl.mem constructions construction.site with
          | true -> ()
          | false -> Hashtbl.add constructions construction.site construction)
        structure
    | _ -> ()
  in
  List.iter
    (fun root ->
      cmt_files_under root
      |> List.iter (fun cmt_path ->
        match read_cmt cmt_path with
        | () -> ()
        | exception exn ->
          Printf.eprintf
            "[type_table] skipping %s: %s\n%!"
            cmt_path
            (Printexc.to_string exn)))
    roots;
  Hashtbl.fold
    (fun _ (c : Construction.t) acc ->
      let type_name, immutable =
        match Hashtbl.find_opt declarations c.declaration_key with
        | Some { Declaration.display_name; immutable } ->
          display_name, immutable
        | None -> c.fallback_name, c.fallback_immutable
      in
      { Site.site = c.site; type_name; words = c.words; immutable } :: acc)
    constructions
    []
  |> List.sort (fun (a : Site.t) (b : Site.t) ->
    String.compare a.site b.site)
;;

let to_json (rows : Site.t list) : Yojson.Safe.t =
  `Assoc
    [ ( "sites"
      , `List
          (List.map
             (fun (row : Site.t) ->
               `Assoc
                 [ "site", `String row.site
                 ; "type", `String row.type_name
                 ; "words", `Int row.words
                 ; "immutable", `Bool row.immutable
                 ])
             rows) )
    ]
;;
