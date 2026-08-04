open Core

type entry =
  { file : string
  ; line : int
  ; function_name : string
  ; measurement : Measurement.t
  ; leaks : Memprof.Leak_report.t
    (* what this binding left outstanding, by allocating call site -
       already narrowed to this call's window by [Runtime.bench] *)
  ; types : Type_counts.t
    (* record constructions in the same window, by constructing site -
       resolved to actual type names at export, if a table is given *)
  }

(* Prepended as measurements finish, so this holds them newest-first. *)
let entries : entry list ref = ref []

let record ~file ~line ~function_name ~leaks ~types measurement =
  entries := { file; line; function_name; measurement; leaks; types } :: !entries
;;

let env_var = "PROFILE_TRACE"
let type_table_env_var = "PROFILE_TYPE_TABLE"

(* The site -> (type, words-per-alloc) table the type_table/ tool wrote
   by reading the build's .cmt files. The runtime cannot build this
   itself: the ppx that plants the counters runs before the type checker
   (no types exist yet), and the typedtree only reaches disk after this
   library is already compiled — so the join is deferred all the way to
   here, the last moment before export. Absent or unreadable, sites are
   exported unresolved rather than dropped: a table should never be able
   to make data disappear. *)
module Type_table = struct
  module Row = struct
    type t =
      { type_name : string
      ; words_per_alloc : int (* 0 is real: [@@unboxed] records allocate nothing *)
      ; immutable : bool
        (* no mutable field anywhere in the declaration - the property
           that lets the compiler lift a constant literal of this type
           to static data. Defaults to [false] when a (pre-mutability)
           table omits it: an unprovable drop must not happen. *)
      }
  end

  type t = Row.t String.Map.t

  let empty : t = String.Map.empty

  (* No [%message] here: this library is compiled without ppx
     preprocessing, so errors are built with plain strings. *)
  let load ~filename : t Or_error.t =
    match
      let open Yojson.Safe.Util in
      Yojson.Safe.from_file filename
      |> member "sites"
      |> to_list
      |> List.map ~f:(fun site ->
        ( member "site" site |> to_string
        , { Row.type_name = member "type" site |> to_string
          ; words_per_alloc = member "words" site |> to_int
          ; immutable =
              (match member "immutable" site with
               | `Bool immutable -> immutable
               | _ -> false)
          } ))
      |> String.Map.of_alist_reduce ~f:(fun first _ -> first)
    with
    | table -> Ok table
    | exception exn ->
      Or_error.error_string
        ("type table " ^ filename ^ " unusable: " ^ Exn.to_string exn)
  ;;
end

(* babel_trace.json: a wall per source file in first-measured order, a
   shelf per profiled binding sorted by line. A binding measured more than
   once (the profiled function re-entered from the top level) keeps only
   its latest measurement — one shelf per binding is the contract. *)
let to_yojson ~(type_table : Type_table.t) () : Yojson.Safe.t =
  let in_order = List.rev !entries in
  let shelf_key e = e.file, e.line, e.function_name in
  let key_equal (file, line, name) (file', line', name') =
    String.equal file file' && line = line' && String.equal name name'
  in
  let latest_per_shelf =
    List.fold in_order ~init:[] ~f:(fun acc e ->
      (shelf_key e, e) :: List.Assoc.remove acc (shelf_key e) ~equal:key_equal)
    |> List.rev_map ~f:snd
  in
  let files_in_order =
    List.fold latest_per_shelf ~init:[] ~f:(fun acc e ->
      if List.mem acc e.file ~equal:String.equal then acc else e.file :: acc)
    |> List.rev
  in
  (* A leak entry is keyed by allocating call site, which is not the same
     thing as the binding it hangs under: the site may be a line no
     [let%profile] wraps (a caller's line, reached by walking out of the
     stdlib), and one binding usually owns several. What makes the nesting
     honest is that [Runtime.bench] has already narrowed each list to the
     window of one profiled call, so every entry here was retained by this
     shelf's binding. Position is exported in parts so a consumer can place
     an entry by file and line without parsing the display string. *)
  let leak_to_json (e : Memprof.Leak_report.Entry.t) =
    let position =
      match e.location with
      | None -> []
      | Some l ->
        [ "file", `String l.Memprof.Site_location.file
        ; "line", `Int l.line
        ; "function", `String l.function_name
        ]
    in
    `Assoc
      ((("site", `String e.call_site) :: position)
       @ [ "allocs", `Int e.outstanding_allocs
         ; "words", `Int e.outstanding_words
         ])
  in
  (* The size histogram is the one output that is a distribution, not a
     scalar, so it cannot ride [per_call]: those values are fitted slopes
     and a fit needs a single number. It travels per shelf instead,
     summed bucket-wise across the run's samples - counts from different
     batch sizes add, and the shape is what the chart reads. *)
  let sizes_to_json (m : Measurement.t) ~(heap : Memprof.Stat.t -> Memprof.Stat.Counts.t) =
    let total =
      Array.fold
        m.samples
        ~init:(Memprof.Stat.Counts.Sizes.zero ())
        ~f:(fun acc (s : Sample_structure.t) ->
          Memprof.Stat.Counts.Sizes.merge acc (heap s.memprof_stats).sizes)
    in
    `List
      (Memprof.Stat.Counts.Sizes.to_buckets total
       |> List.map ~f:(fun (label, count) ->
         `Assoc [ "bucket", `String label; "count", `Int count ]))
  in
  (* What this window's record constructions were made of, per TYPE - the
     site counters joined against the .cmt-derived table and summed by
     the type they resolve to. A site the table does not know stays its
     own row, displayed as the bare site in angle brackets with [words]
     null: the count is still real, only its identity is missing (stale
     table, or a build whose .cmt was never read). Word totals are exact,
     not sampled - count × compile-time size - but they are the window's
     GROSS construction total (every run [Runtime.bench] made), the same
     basis as [sizes], and an upper bound where the optimizer lifted a
     construction the ppx's constant test could not see. *)
  let types_to_json (counts : Type_counts.t) =
    let rows =
      (* A site the ppx tagged as a constant literal is dropped once the
         table proves its type immutable: the compiler lifted that block
         to static data and no construction happens at run time. A
         constant-looking site of a MUTABLE type allocates fresh every
         evaluation and stays. Unresolved constant sites also stay -
         a drop needs proof, and over-reporting is the safe direction. *)
      List.filter counts ~f:(fun (e : Type_counts.Entry.t) ->
        match e.constant, Map.find type_table e.site with
        | true, Some { Type_table.Row.immutable; _ } -> not immutable
        | true, None | false, _ -> true)
      |> List.map ~f:(fun (e : Type_counts.Entry.t) ->
        match Map.find type_table e.site with
        | Some { Type_table.Row.type_name; words_per_alloc; immutable = _ } ->
          type_name, (e.count, Some (e.count * words_per_alloc))
        | None -> "<" ^ e.site ^ ">", (e.count, None))
      |> String.Map.of_alist_multi
      |> Map.to_alist
      |> List.map ~f:(fun (type_name, occurrences) ->
        (* several sites, one type: sum them - per-type is the report.
           Unresolved keys are unique (each is its own site), so their
           lists are singletons and the fold is a no-op for them. *)
        let allocs = List.sum (module Int) occurrences ~f:fst in
        let words =
          List.fold occurrences ~init:(Some 0) ~f:(fun acc (_, words) ->
            Option.map2 acc words ~f:( + ))
        in
        type_name, allocs, words)
    in
    let sorted =
      (* fattest first, like every other list in the export; rows whose
         size the table could not supply sort by allocs, after the rest *)
      List.sort rows ~compare:(fun (_, allocs, words) (_, allocs', words') ->
        match words, words' with
        | Some w, Some w' ->
          (match Int.compare w' w with
           | 0 -> Int.compare allocs' allocs
           | c -> c)
        | Some _, None -> -1
        | None, Some _ -> 1
        | None, None -> Int.compare allocs' allocs)
    in
    `List
      (List.map sorted ~f:(fun (type_name, allocs, words) ->
         `Assoc
           [ "type", `String type_name
           ; "allocs", `Int allocs
           ; ( "words"
             , match words with
               | Some words -> `Int words
               | None -> `Null )
           ]))
  in
  let shelf_to_json e =
    `Assoc
      [ "function", `String e.function_name
      ; "line", `Int e.line
      ; "per_call", Measurement.per_call_to_yojson e.measurement
      ; "summary", Measurement.summary_to_yojson e.measurement
      ; "samples", Measurement.samples_to_yojson e.measurement
      ; "leaks", `List (List.map e.leaks ~f:leak_to_json)
      ; ( "sizes"
        , `Assoc
            [ "minor", sizes_to_json e.measurement ~heap:(fun s -> s.minor)
            ; "major", sizes_to_json e.measurement ~heap:(fun s -> s.major)
            ] )
      ; "types", types_to_json e.types
      ]
  in
  let wall_to_json file =
    let shelves =
      List.filter latest_per_shelf ~f:(fun e -> String.equal e.file file)
      |> List.sort ~compare:(fun a b -> Int.compare a.line b.line)
    in
    `Assoc
      [ "file", `String file
      ; "shelves", `List (List.map shelves ~f:shelf_to_json)
      ]
  in
  `Assoc [ "walls", `List (List.map files_in_order ~f:wall_to_json) ]
;;

(* A missing table is the normal case (the tool is an extra, manual
   step); a table that is present but unusable gets one stderr line and
   the export proceeds unresolved - at_exit is no place to crash, and
   the counts are real either way. *)
let save ~filename =
  let type_table =
    match Sys.getenv type_table_env_var with
    | None -> Type_table.empty
    | Some table_filename ->
      (match Type_table.load ~filename:table_filename with
       | Ok table -> table
       | Error error ->
         Printf.eprintf "[profile] %s\n%!" (Error.to_string_hum error);
         Type_table.empty)
  in
  Yojson.Safe.to_file filename (to_yojson ~type_table ())
;;

(* Exporting is opt-in via the environment so plain runs stay report-only:
   the collector always accumulates (a handful of records), but only an
   exit with [PROFILE_TRACE=path] set writes the file. *)
let () =
  at_exit (fun () ->
    match Sys.getenv env_var with
    | None -> ()
    | Some filename -> save ~filename)
;;
