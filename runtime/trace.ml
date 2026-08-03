open Core

type entry =
  { file : string
  ; line : int
  ; function_name : string
  ; measurement : Measurement.t
  ; leaks : Memprof.Leak_report.t
    (* what this binding left outstanding, by allocating call site -
       already narrowed to this call's window by [Runtime.bench] *)
  }

(* Prepended as measurements finish, so this holds them newest-first. *)
let entries : entry list ref = ref []

let record ~file ~line ~function_name ~leaks measurement =
  entries := { file; line; function_name; measurement; leaks } :: !entries
;;

let env_var = "PROFILE_TRACE"

(* babel_trace.json: a wall per source file in first-measured order, a
   shelf per profiled binding sorted by line. A binding measured more than
   once (the profiled function re-entered from the top level) keeps only
   its latest measurement — one shelf per binding is the contract. *)
let to_yojson () : Yojson.Safe.t =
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

let save ~filename = Yojson.Safe.to_file filename (to_yojson ())

(* Exporting is opt-in via the environment so plain runs stay report-only:
   the collector always accumulates (a handful of records), but only an
   exit with [PROFILE_TRACE=path] set writes the file. *)
let () =
  at_exit (fun () ->
    match Sys.getenv env_var with
    | None -> ()
    | Some filename -> save ~filename)
;;
