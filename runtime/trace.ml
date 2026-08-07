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
      (shelf_key e, e)
      :: List.Assoc.remove acc (shelf_key e) ~equal:key_equal)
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
  (* A site's outstanding level at the end of each measured batch,
     against cumulative runs — the time axis a single snapshot lacks.
     The slope of that series is the site's leak RATE (words retained
     per call): the one number that separates a genuine leak (log_event,
     ~10k w/call forever) from a large legitimate allocation
     (alloc_large, huge level, ~zero slope). Ordinary least squares
     with an intercept, so pre-window outstanding — a constant offset in
     every level — cancels out of the slope. *)
  let site_series (m : Measurement.t) ~site =
    Array.fold m.samples ~init:(0, []) ~f:(fun (runs_so_far, acc) sample ->
      let runs_so_far = runs_so_far + sample.Sample_structure.runs in
      let words =
        List.Assoc.find
          sample.memprof_stats.Memprof.Stat.outstanding_by_site
          site
          ~equal:String.equal
        |> Option.value ~default:0
      in
      runs_so_far, (runs_so_far, words) :: acc)
    |> snd
    |> List.rev
  in
  let slope_of_series series =
    match series with
    | [] | [ _ ] -> None
    | series ->
      let n = Float.of_int (List.length series) in
      let xs = List.map series ~f:(fun (runs, _) -> Float.of_int runs) in
      let ys = List.map series ~f:(fun (_, words) -> Float.of_int words) in
      let x_mean = List.sum (module Float) xs ~f:Fn.id /. n in
      let y_mean = List.sum (module Float) ys ~f:Fn.id /. n in
      let covariance =
        List.sum
          (module Float)
          (List.zip_exn xs ys)
          ~f:(fun (x, y) -> (x -. x_mean) *. (y -. y_mean))
      in
      let variance =
        List.sum (module Float) xs ~f:(fun x -> (x -. x_mean) **. 2.)
      in
      if Float.(variance <= 0.) then None else Some (covariance /. variance)
  in
  let leak_to_json (m : Measurement.t) (e : Memprof.Leak_report.Entry.t) =
    let position =
      match e.location with
      | None -> []
      | Some l ->
        [ "file", `String l.Memprof.Site_location.file
        ; "line", `Int l.line
        ; "function", `String l.function_name
        ]
    in
    let series = site_series m ~site:e.call_site in
    `Assoc
      ((("site", `String e.call_site) :: position)
       @ [ "allocs", `Int e.outstanding_allocs
         ; "words", `Int e.outstanding_words
         ; ( "rate"
           , match slope_of_series series with
             | Some rate -> `Float rate
             | None -> `Null )
         ; ( "series"
           , `List
               (List.map series ~f:(fun (runs, words) ->
                  `Assoc [ "runs", `Int runs; "words", `Int words ])) )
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
      ; "models", Measurement.models_to_yojson e.measurement
      ; "summary", Measurement.summary_to_yojson e.measurement
      ; "samples", Measurement.samples_to_yojson e.measurement
      ; ( "leaks"
        , (* rate first, not size: the slope is the leak signal, and the
             biggest level is routinely the most innocent row *)
          let rate (entry : Memprof.Leak_report.Entry.t) =
            slope_of_series (site_series e.measurement ~site:entry.call_site)
          in
          let sorted =
            List.sort e.leaks ~compare:(fun a b ->
              match rate a, rate b with
              | Some ra, Some rb ->
                (match Float.compare rb ra with
                 | 0 -> Int.compare b.outstanding_words a.outstanding_words
                 | c -> c)
              | Some _, None -> -1
              | None, Some _ -> 1
              | None, None ->
                Int.compare b.outstanding_words a.outstanding_words)
          in
          `List (List.map sorted ~f:(leak_to_json e.measurement)) )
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

(* ——— Merge-on-save ———

   When [save] finds an existing trace at [filename], the fresh run merges
   into it instead of replacing it: every shelf measured this run tucks the
   file's previous measurement into its ["baseline"] field, and everything
   the run did not measure — shelves filtered out by PROFILE_ONLY, whole
   walls, fields this writer doesn't know about — rides along verbatim. That
   keeps comparison inside one file, which is what lets the hosted viewer
   render a before/after from a single drop.

   The merge works on raw JSON rather than re-parsing into typed values: a
   shelf written by a newer (or older) runtime keeps whatever fields it
   carries. *)

let member name = function
  | `Assoc fields -> List.Assoc.find fields name ~equal:String.equal
  | _ -> None
;;

let member_exn name json =
  match member name json with
  | Some v -> v
  | None -> raise_s [%message "Trace.merge: missing field" (name : string)]
;;

let to_list_exn = function
  | `List l -> l
  | _ -> raise_s [%message "Trace.merge: expected a list"]
;;

let to_string_exn = function
  | `String s -> s
  | _ -> raise_s [%message "Trace.merge: expected a string"]
;;

let to_int_exn = function
  | `Int i -> i
  | _ -> raise_s [%message "Trace.merge: expected an int"]
;;

let wall_file w = to_string_exn (member_exn "file" w)
let wall_shelves w = to_list_exn (member_exn "shelves" w)
let shelf_function s = to_string_exn (member_exn "function" s)
let shelf_line s = to_int_exn (member_exn "line" s)

(* The previous shelf backing a fresh one is matched by function name: an
   edited function usually moves lines, so the line can't be identity. Exact
   (function, line) pairs claim first, so when a file profiles two bindings
   with the same name (nested modules) the unmoved one can't steal the
   other's history; leftovers pair by name in shelf order. Each previous
   shelf backs at most one fresh shelf. *)
let pair_with_previous ~previous_shelves ~fresh_shelves =
  let claimed = Array.create ~len:(List.length previous_shelves) false in
  let claim ~accept fresh_shelf =
    List.findi previous_shelves ~f:(fun i prev ->
      (not claimed.(i)) && accept ~prev ~fresh:fresh_shelf)
    |> Option.map ~f:(fun (i, prev) ->
      claimed.(i) <- true;
      prev)
  in
  let same_name ~prev ~fresh =
    String.equal (shelf_function prev) (shelf_function fresh)
  in
  let exact ~prev ~fresh =
    same_name ~prev ~fresh && shelf_line prev = shelf_line fresh
  in
  let exact_pairs =
    List.map fresh_shelves ~f:(fun fresh -> fresh, claim ~accept:exact fresh)
  in
  let pairs =
    List.map exact_pairs ~f:(fun (fresh, matched) ->
      match matched with
      | Some _ as m -> fresh, m
      | None -> fresh, claim ~accept:same_name fresh)
  in
  let kept = List.filteri previous_shelves ~f:(fun i _ -> not claimed.(i)) in
  pairs, kept
;;

(* The baseline holds the previous [per_call] + [samples] (the fitted slopes
   and the scatter behind them) — plus [models] when the previous run wrote
   it, so the viewer can score the old fit the same way it scores the new
   one. A previous shelf's own [baseline] is dropped — one baseline deep,
   last run only. *)
let with_baseline ~previous fresh_shelf =
  let baseline =
    `Assoc
      ([ "per_call", member_exn "per_call" previous
       ; "samples", member_exn "samples" previous
       ]
       @
       match member "models" previous with
       | Some models -> [ "models", models ]
       | None -> [])
  in
  match fresh_shelf with
  | `Assoc fields ->
    `Assoc
      (List.Assoc.remove fields "baseline" ~equal:String.equal
       @ [ "baseline", baseline ])
  | other -> other
;;

let merge ~previous ~fresh =
  let previous_walls = to_list_exn (member_exn "walls" previous) in
  let fresh_walls = to_list_exn (member_exn "walls" fresh) in
  let find_wall walls file =
    List.find walls ~f:(fun w -> String.equal (wall_file w) file)
  in
  let merge_wall previous_wall fresh_wall =
    let pairs, kept =
      pair_with_previous
        ~previous_shelves:(wall_shelves previous_wall)
        ~fresh_shelves:(wall_shelves fresh_wall)
    in
    let merged =
      List.map pairs ~f:(fun (fresh_shelf, matched) ->
        match matched with
        | Some previous -> with_baseline ~previous fresh_shelf
        | None -> fresh_shelf)
    in
    let shelves =
      List.stable_sort (merged @ kept) ~compare:(fun a b ->
        Int.compare (shelf_line a) (shelf_line b))
    in
    (* Fresh wall fields win, but wall-level fields only the previous file
       carries (written by another runtime version) ride along. *)
    match fresh_wall, previous_wall with
    | `Assoc fresh_fields, `Assoc previous_fields ->
      let merged_fields =
        List.map fresh_fields ~f:(fun (name, v) ->
          if String.equal name "shelves"
          then name, `List shelves
          else name, v)
      in
      let fresh_has name =
        List.Assoc.mem fresh_fields name ~equal:String.equal
      in
      `Assoc
        (merged_fields
         @ List.filter previous_fields ~f:(fun (name, _) ->
           not (fresh_has name)))
    | other, _ -> other
  in
  (* Previous file's wall order first — a filtered rerun shouldn't reshuffle
     the library — then walls new to this run in their fresh order. *)
  let merged_walls =
    List.map previous_walls ~f:(fun previous_wall ->
      match find_wall fresh_walls (wall_file previous_wall) with
      | Some fresh_wall -> merge_wall previous_wall fresh_wall
      | None -> previous_wall)
    @ List.filter fresh_walls ~f:(fun fresh_wall ->
      Option.is_none (find_wall previous_walls (wall_file fresh_wall)))
  in
  `Assoc [ "walls", `List merged_walls ]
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
  let fresh = to_yojson ~type_table () in
  let trace =
    if Stdlib.Sys.file_exists filename
    then (
      match merge ~previous:(Yojson.Safe.from_file filename) ~fresh with
      | merged -> merged
      | exception exn ->
        eprintf
          "[profile] %s exists but is not a mergeable trace (%s); writing a \
           fresh trace\n\
           %!"
          filename
          (Exn.to_string exn);
        fresh)
    else fresh
  in
  (* [save] runs from at_exit: an unwritable path (say, a directory) must
     cost the warning below, never the program's exit status. *)
  match Yojson.Safe.to_file filename trace with
  | () -> ()
  | exception exn ->
    eprintf
      "[profile] could not write %s (%s); trace not saved\n%!"
      filename
      (Exn.to_string exn)
;;

module For_testing = struct
  let merge = merge
end

(* Exporting is opt-in via the environment so plain runs stay report-only:
   the collector always accumulates (a handful of records), but only an exit
   with [PROFILE_TRACE=path] set writes the file. *)
let () =
  at_exit (fun () ->
    match Sys.getenv env_var with
    | None -> ()
    | Some filename -> save ~filename)
;;
